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

--  Check that the HTTP/2 client handles frames received for the request
--  stream while it is waiting for the flow-control window to send the rest
--  of the request body.
--
--  A minimal HTTP/2 server accepts five connections in sequence. For each
--  one the client sends a request with a body larger than the initial
--  window (65_535 bytes) and is blocked once the window is used:
--
--  1. The server sends the response HEADERS (without END_STREAM) then
--     WINDOW_UPDATE frames. When the whole request has been received, it
--     sends the response DATA. The response headers received while sending
--     the request must not be lost (RFC 7540 5.1 and 8.1).
--
--  2. The server resets the stream with REFUSED_STREAM, the request has not
--     been processed and it is retried on a new connection (RFC 7540 8.1.4) as
--     the connection Retry is set to 1.
--
--  3. The server reads the retried request and answers it.
--
--  4. The server resets the stream with INTERNAL_ERROR, the client must
--     return an error at once instead of waiting for a response.
--
--  5. The server sends the complete response but does not reset the stream
--     (this is optional, RFC 7540 8.1). The client stops sending the request
--     body and must reset the stream itself to close the request side.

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
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;

procedure H2_Client_Early_Response is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   Window : constant := 65_535;
   --  Initial flow-control window, for the connection and the stream

   Size   : constant := 200_000;
   --  Size of the request bodies

   Listener : Net.Socket_Type'Class := Net.Socket (False);

   ------------
   -- Server --
   ------------

   task Server is
      entry Start;
   end Server;

   task body Server is

      procedure Serve (Id : Positive);
      --  Accept a connection and serve it as described above

      -----------
      -- Serve --
      -----------

      procedure Serve (Id : Positive) is
         Sock      : Net.Socket_Type'Class := Net.Socket (False);
         Settings  : aliased HTTP2.Connection.Object;
         Enc_Table : aliased HTTP2.HPACK.Table.Object;
         Preface   : Stream_Element_Array
                       (HTTP2.Client_Connection_Preface'Range);
         Received  : Natural := 0;
         SID       : HTTP2.Stream_Id := 0;
         Reset     : Boolean := False;
         Code      : HTTP2.Error_Codes := HTTP2.C_No_Error;
         --  RST_STREAM received from the client

         procedure Read_Request (Until_End : Boolean);
         --  Read the request until the client has used the whole window or
         --  until the end of the request if Until_End is set.

         procedure Send_Headers;
         --  Send the response headers

         procedure Send_Window_Update;
         --  Open the connection and stream windows to receive the whole body

         ------------------
         -- Read_Request --
         ------------------

         procedure Read_Request (Until_End : Boolean) is
         begin
            loop
               declare
                  Frame : constant HTTP2.Frame.Object'Class :=
                            HTTP2.Frame.Read (Sock, Settings);
               begin
                  if Frame.Kind = K_Data then
                     Received := Received
                       + HTTP2.Frame.Data.Object (Frame).Payload_Length;
                  end if;

                  if Frame.Stream_Id /= 0 then
                     SID := Frame.Stream_Id;
                  end if;

                  exit when (if Until_End
                             then Frame.Stream_Id /= 0
                               and then Frame.Has_Flag
                                          (HTTP2.Frame.End_Stream_Flag)
                             else Received >= Window);
               end;
            end loop;
         end Read_Request;

         ------------------
         -- Send_Headers --
         ------------------

         procedure Send_Headers is
            List : AWS.Headers.List;
         begin
            List.Add (":status", "200");
            List.Add ("content-type", MIME.Text_Plain);
            List.Add ("content-length", "2");

            HTTP2.Frame.Headers.Create
              (Enc_Table'Access, Settings'Access, SID, List,
               Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock);
         end Send_Headers;

         ------------------------
         -- Send_Window_Update --
         ------------------------

         procedure Send_Window_Update is
         begin
            HTTP2.Frame.Window_Update.Create (0, Size).Send (Sock);
            HTTP2.Frame.Window_Update.Create (SID, Size).Send (Sock);
         end Send_Window_Update;

      begin
         Listener.Accept_Socket (Sock);
         Sock.Set_Timeout (5.0);

         Net.Buffered.Read (Sock, Preface);

         HTTP2.Frame.Settings.Create
           (HTTP2.Frame.Settings.Set'
              [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, Window)])
           .Send (Sock);

         Read_Request (Until_End => False);

         Put_Line
           ("server: connection" & Id'Image & ", stream" & SID'Image
            & ", client blocked after" & Received'Image & " bytes");

         case Id is
            when 1 =>
               Send_Headers;
               Send_Window_Update;
               Read_Request (Until_End => True);

               Put_Line
                 ("server: connection" & Id'Image
                  & ", headers sent early, received" & Received'Image
                  & " bytes");

               HTTP2.Frame.Data.Create (SID, "ok").Send (Sock);

            when 2 =>
               HTTP2.Frame.RST_Stream.Create
                 (HTTP2.C_Refused_Stream, SID).Send (Sock);

            when 3 =>
               Send_Window_Update;
               Read_Request (Until_End => True);

               Put_Line
                 ("server: connection" & Id'Image & ", received"
                  & Received'Image & " bytes");

               Send_Headers;
               HTTP2.Frame.Data.Create (SID, "ok").Send (Sock);

            when 4 =>
               HTTP2.Frame.RST_Stream.Create
                 (HTTP2.C_Internal_Error, SID).Send (Sock);

            when others =>
               Send_Headers;
               HTTP2.Frame.Data.Create (SID, "ok").Send (Sock);
         end case;

         --  Wait for the client to close the connection

         begin
            loop
               declare
                  Frame : constant HTTP2.Frame.Object'Class :=
                            HTTP2.Frame.Read (Sock, Settings);
               begin
                  if Frame.Kind = K_Headers then
                     Put_Line
                       ("server: connection" & Id'Image
                        & ", unexpected new stream" & Frame.Stream_Id'Image);

                  elsif Frame.Kind = K_RST_Stream then
                     Reset := True;
                     Code  := HTTP2.Frame.RST_Stream.Object (Frame).Error;
                  end if;
               end;
            end loop;
         exception
            when Net.Socket_Error =>
               Net.Shutdown (Sock);
         end;

         --  Reported once the client has closed the connection to get a
         --  deterministic output.

         if Reset then
            Put_Line
              ("server: connection" & Id'Image & ", stream" & SID'Image
               & " reset by the client, " & Code'Image);
         end if;
      end Serve;

   begin
      --  Wait for the listener to be ready

      accept Start;

      for Id in 1 .. 5 loop
         Serve (Id);
      end loop;

   exception
      when E : others =>
         Put_Line ("server error: " & Exceptions.Exception_Message (E));
   end Server;

   ----------
   -- Post --
   ----------

   procedure Post (Retry : Natural) is
      Connection : Client.HTTP_Connection;
      Result     : Response.Data;
   begin
      Client.Create
        (Connection,
         "http://127.0.0.1:" & Utils.Image (Listener.Get_Port),
         Retry        => Retry,
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => HTTPv2);

      Client.Post
        (Connection, Result,
         Data         => Stream_Element_Array'(1 .. Size => 16#41#),
         Content_Type => MIME.Text_Plain,
         URI          => "/upload");

      Put_Line
        ("client: status=" & Messages.Image (Response.Status_Code (Result))
         & " body=""" & Response.Message_Body (Result) & '"');

      Client.Close (Connection);
   end Post;

begin
   Listener.Bind (0, "127.0.0.1");
   Listener.Listen;

   Server.Start;

   Post (Retry => 0);
   Post (Retry => 1);
   Post (Retry => 0);
   Post (Retry => 0);

   Net.Shutdown (Listener);

exception
   when E : others =>
      Put_Line ("client error: " & Exceptions.Exception_Information (E));
      Net.Shutdown (Listener);
end H2_Client_Early_Response;
