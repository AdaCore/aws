------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                       Copyright (C) 2026, AdaCore                        --
--                                                                          --
--  This is free software;  you can redistribute it  and/or modify it       --
--  under terms of the  GNU General Public License as published  by the     --
--  Free Software  Foundation;  either version 3,  or (at your option) any  --
--  later version.  This software is distributed in the hope  that it will  --
--  be useful, but WITHOUT ANY WARRANTY;  without even the implied warranty --
--  of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU     --
--  General Public License for  more details.                               --
--                                                                          --
--  You should have  received  a copy of the GNU General  Public  License   --
--  distributed  with  this  software;   see  file COPYING3.  If not, go    --
--  to http://www.gnu.org/licenses for a complete copy of the license.      --
------------------------------------------------------------------------------

--  Check that the HTTP/2 client decodes the header blocks received for a
--  stream it does not wait for. Such frames are discarded but the header
--  compression state must be kept (RFC 7540 4.3).
--
--  A minimal HTTP/2 server answers a first request, then before answering
--  the second request it sends a header block on the first stream split
--  into a HEADERS and a CONTINUATION frame. The headers of the second answer
--  are encoded as references to the dynamic table entries added by this
--  header block.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Client;
with AWS.Headers;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Continuation;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Client_Ignored_Headers is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   Listener : Net.Socket_Type'Class := Net.Socket (False);

   ------------
   -- Server --
   ------------

   task Server is
      entry Start;
   end Server;

   task body Server is
      Sock      : Net.Socket_Type'Class := Net.Socket (False);
      Settings  : aliased HTTP2.Connection.Object;
      Enc_Table : aliased HTTP2.HPACK.Table.Object;
      Preface   : Stream_Element_Array (HTTP2.Client_Connection_Preface'Range);

      function Read_Request return HTTP2.Stream_Id;
      --  Read a request and returns its stream id

      procedure Send_Answer
        (SID : HTTP2.Stream_Id; With_Stray_Headers : Boolean);
      --  Send the answer for the request on stream SID

      ------------------
      -- Read_Request --
      ------------------

      function Read_Request return HTTP2.Stream_Id is
      begin
         loop
            declare
               Frame : constant HTTP2.Frame.Object'Class :=
                         HTTP2.Frame.Read (Sock, Settings);
            begin
               if Frame.Stream_Id /= 0
                 and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
               then
                  return Frame.Stream_Id;
               end if;
            end;
         end loop;
      end Read_Request;

      -----------------
      -- Send_Answer --
      -----------------

      procedure Send_Answer
        (SID : HTTP2.Stream_Id; With_Stray_Headers : Boolean)
      is
         List : AWS.Headers.List;
      begin
         List.Add (":status", "200");
         List.Add ("content-length", "2");

         --  These headers have been added into the dynamic table by the stray
         --  header block, so they are encoded as references to the dynamic
         --  table here. Names not in the static table are used as the static
         --  table is looked up first for a name.

         if With_Stray_Headers then
            List.Add ("x-stray-a", "value-a");
            List.Add ("x-stray-b", "value-b");
         end if;

         HTTP2.Frame.Headers.Create
           (Enc_Table'Access, Settings'Access, SID, List,
            Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock);

         HTTP2.Frame.Data.Create (SID, "ok").Send (Sock);
      end Send_Answer;

      First, Second : HTTP2.Stream_Id;

   begin
      --  Wait for the listener to be ready

      accept Start;

      Listener.Accept_Socket (Sock);
      Sock.Set_Timeout (5.0);

      Net.Buffered.Read (Sock, Preface);

      HTTP2.Frame.Settings.Create
        (HTTP2.Frame.Settings.Set'
           [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
        .Send (Sock);

      First := Read_Request;
      Send_Answer (First, With_Stray_Headers => False);

      Second := Read_Request;

      --  Header block for the first stream, split into two frames

      declare
         Part_1, Part_2 : AWS.Headers.List;
      begin
         Part_1.Add ("x-stray-a", "value-a");
         Part_2.Add ("x-stray-b", "value-b");

         HTTP2.Frame.Headers.Create
           (Enc_Table'Access, Settings'Access, First, Part_1,
            Flags => HTTP2.Frame.End_Stream_Flag).Send (Sock);

         HTTP2.Frame.Continuation.Create
           (Enc_Table'Access, Settings'Access, First, Part_2,
            End_Headers => True).Send (Sock);
      end;

      Send_Answer (Second, With_Stray_Headers => True);

      --  Wait for the client to close the connection

      begin
         loop
            declare
               Frame : constant HTTP2.Frame.Object'Class :=
                         HTTP2.Frame.Read (Sock, Settings) with Unreferenced;
            begin
               null;
            end;
         end loop;
      exception
         when Net.Socket_Error =>
            Net.Shutdown (Sock);
      end;

   exception
      when E : others =>
         Put_Line ("server error: " & Exceptions.Exception_Message (E));
   end Server;

   Connection : Client.HTTP_Connection;

   ---------
   -- Get --
   ---------

   procedure Get (Label : String) is
      Result : Response.Data;
   begin
      Put_Line (Label);

      Client.Get (Connection, Result, URI => "/");

      Put_Line
        ("   status=" & Messages.Image (Response.Status_Code (Result))
         & " body=""" & Response.Message_Body (Result) & '"'
         & " x-stray-a=" & Response.Header (Result, "x-stray-a")
         & " x-stray-b=" & Response.Header (Result, "x-stray-b"));
   end Get;

begin
   Listener.Bind (0, "127.0.0.1");
   Listener.Listen;

   Server.Start;

   Client.Create
     (Connection,
      "http://127.0.0.1:" & Utils.Image (Listener.Get_Port),
      Timeouts     => Client.Timeouts (Each => 5.0),
      HTTP_Version => HTTPv2);

   Get ("first request");
   Get ("second request, after a header block for the first stream");

   Client.Close (Connection);
   Net.Shutdown (Listener);

exception
   when E : others =>
      Put_Line ("client error: " & Exceptions.Exception_Information (E));
      Client.Close (Connection);
      Net.Shutdown (Listener);
end H2_Client_Ignored_Headers;
