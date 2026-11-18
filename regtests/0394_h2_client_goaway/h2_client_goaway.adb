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

--  Check the handling of GOAWAY frames by the HTTP/2 client.
--
--  A minimal HTTP/2 server accepts four connections in sequence, all the
--  requests are sent using the same client connection object:
--
--  1. The server never sends WINDOW_UPDATE frames. Once the client has used
--     the whole initial window (65_535 bytes) and is blocked, the server
--     sends a GOAWAY frame with an error, a 413 status code and a message.
--     The client must return this as the response and not wait for more
--     frames.
--
--  2. The server sends a GOAWAY frame without error (graceful shutdown)
--     followed by the response for the request.
--
--  3. The server answers the request, this checks that a new connection has
--     been opened after the graceful shutdown. A second request is then
--     received on this connection (stream 3). The server sends a GOAWAY
--     frame without error whose last stream id is 1 and no response. This
--     second request has not been processed, the client must not wait for a
--     response and retries it (RFC 7540 8.1.4) as the connection Retry is set
--     to 1.
--
--  4. The server answers the request retried from the third connection.
--
--  After a GOAWAY no new stream must be opened on the connection (RFC 7540
--  6.8), so the client must open a new connection for the next request. The
--  first stream of each new connection must be stream 1.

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
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Client_GoAway is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   Window : constant := 65_535;
   --  Initial flow-control window, for the connection and the stream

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
      begin
         Listener.Accept_Socket (Sock);
         Sock.Set_Timeout (5.0);

         Net.Buffered.Read (Sock, Preface);

         HTTP2.Frame.Settings.Create
           (HTTP2.Frame.Settings.Set'
              [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, Window)])
           .Send (Sock);

         --  Read the request, for the first connection until the client has
         --  used the whole window, otherwise until the end of the request.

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

               exit when (if Id = 1
                          then Received >= Window
                          else Frame.Stream_Id /= 0
                            and then Frame.Has_Flag
                                       (HTTP2.Frame.End_Stream_Flag));
            end;
         end loop;

         Put_Line
           ("server: connection" & Id'Image & ", stream" & SID'Image
            & ", received" & Received'Image & " bytes");

         if Id = 1 then
            HTTP2.Frame.GoAway.Create
              (Stream_Id => SID,
               Error     => HTTP2.C_Refused_Stream,
               Code      => Messages.S413,
               Message   => "request too large").Send (Sock);

         else
            if Id = 2 then
               HTTP2.Frame.GoAway.Create
                 (Stream_Id => SID, Error => HTTP2.C_No_Error).Send (Sock);
            end if;

            declare
               List : AWS.Headers.List;
            begin
               List.Add (":status", "200");
               List.Add ("content-type", MIME.Text_Plain);
               List.Add ("content-length", "2");

               HTTP2.Frame.Headers.Create
                 (Enc_Table'Access, Settings'Access, SID, List,
                  Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock);

               HTTP2.Frame.Data.Create (SID, "ok").Send (Sock);
            end;
         end if;

         if Id = 3 then
            --  Read a second request and send a GOAWAY which does not
            --  include its stream.

            loop
               declare
                  Frame : constant HTTP2.Frame.Object'Class :=
                            HTTP2.Frame.Read (Sock, Settings);
               begin
                  exit when Frame.Stream_Id > SID
                    and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
               end;
            end loop;

            Put_Line
              ("server: connection" & Id'Image
               & ", second request not processed");

            HTTP2.Frame.GoAway.Create
              (Stream_Id => SID, Error => HTTP2.C_No_Error).Send (Sock);
         end if;

         --  Wait for the client to close the connection, the next request
         --  must not be sent on this connection.

         begin
            loop
               declare
                  Frame : constant HTTP2.Frame.Object'Class :=
                            HTTP2.Frame.Read (Sock, Settings);
               begin
                  if Frame.Kind in K_Headers | K_Data then
                     Put_Line
                       ("server: connection" & Id'Image
                        & ", unexpected new stream" & Frame.Stream_Id'Image);
                  end if;
               end;
            end loop;
         exception
            when Net.Socket_Error =>
               Net.Shutdown (Sock);
         end;
      end Serve;

   begin
      --  Wait for the listener to be ready

      accept Start;

      for Id in 1 .. 4 loop
         Serve (Id);
      end loop;

   exception
      when E : others =>
         Put_Line ("server error: " & Exceptions.Exception_Message (E));
   end Server;

   Connection : Client.HTTP_Connection;

   ----------
   -- Post --
   ----------

   procedure Post (Size : Positive) is
      Result : Response.Data;
   begin
      Client.Post
        (Connection, Result,
         Data         => Stream_Element_Array'(1 .. Stream_Element_Offset (Size)
                                               => 16#41#),
         Content_Type => MIME.Text_Plain,
         URI          => "/upload");

      Put_Line
        ("client: status=" & Messages.Image (Response.Status_Code (Result))
         & " body=""" & Response.Message_Body (Result) & '"');
   end Post;

begin
   Listener.Bind (0, "127.0.0.1");
   Listener.Listen;

   Server.Start;

   Client.Create
     (Connection,
      "http://127.0.0.1:" & Utils.Image (Listener.Get_Port),
      Timeouts     => Client.Timeouts (Each => 5.0),
      HTTP_Version => HTTPv2);

   Post (200_000);
   Post (10);
   Post (10);

   --  This request is sent twice, on the third and fourth connections

   Client.Set_Retry (Connection, 1);
   Post (10);

   Client.Close (Connection);
   Net.Shutdown (Listener);

exception
   when E : others =>
      Put_Line ("client error: " & Exceptions.Exception_Information (E));
      Client.Close (Connection);
      Net.Shutdown (Listener);
end H2_Client_GoAway;
