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

--  Check that the HTTP/2 client reports a GOAWAY received while it is waiting
--  for the flow-control window to send the rest of a request body.
--
--  A minimal HTTP/2 server never sends WINDOW_UPDATE frames. Once the client
--  has used the whole initial window (65_535 bytes) and is blocked, the
--  server sends a GOAWAY frame with a 413 status code and message. The
--  client must return this as the response and not wait for more frames.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Client;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Settings;

procedure H2_Client_GoAway is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use all type HTTP2.Frame.Kind_Type;

   Window : constant := 65_535;
   --  Initial flow-control window, for the connection and the stream

   Listener : Net.Socket_Type'Class := Net.Socket (False);

   ------------
   -- Server --
   ------------

   task Server is
      entry Start;
      entry Done;
   end Server;

   task body Server is
      Sock     : Net.Socket_Type'Class := Net.Socket (False);
      Settings : HTTP2.Connection.Object;
      Preface  : Stream_Element_Array (HTTP2.Client_Connection_Preface'Range);
      Received : Natural := 0;
   begin
      --  Wait for the listener to be ready

      accept Start;

      Listener.Accept_Socket (Sock);

      Net.Buffered.Read (Sock, Preface);

      HTTP2.Frame.Settings.Create
        (HTTP2.Frame.Settings.Set'
           [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, Window)])
        .Send (Sock);

      --  Read the request until the client has used the whole window

      while Received < Window loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock, Settings);
         begin
            if Frame.Kind = K_Data then
               Received := Received
                 + HTTP2.Frame.Data.Object (Frame).Payload_Length;
            end if;
         end;
      end loop;

      Put_Line ("server: received" & Received'Image & " bytes");

      HTTP2.Frame.GoAway.Create
        (Stream_Id => 1,
         Error     => HTTP2.C_Refused_Stream,
         Code      => Messages.S413,
         Message   => "request too large").Send (Sock);

      --  Keep the connection open until the client is done

      accept Done;

      Net.Shutdown (Sock);

   exception
      when E : others =>
         Put_Line ("server error: " & Exceptions.Exception_Message (E));
         accept Done;
   end Server;

   Connection : Client.HTTP_Connection;
   Result     : Response.Data;

begin
   Listener.Bind (0, "127.0.0.1");
   Listener.Listen;

   Server.Start;

   Client.Create
     (Connection,
      "http://127.0.0.1:" & Utils.Image (Listener.Get_Port),
      Timeouts     => Client.Timeouts (Each => 5.0),
      HTTP_Version => HTTPv2);

   Client.Post
     (Connection, Result,
      Data         => Stream_Element_Array'(1 .. 200_000 => 16#41#),
      Content_Type => MIME.Text_Plain,
      URI          => "/upload");

   Put_Line
     ("client: status=" & Messages.Image (Response.Status_Code (Result))
      & " body=""" & Response.Message_Body (Result) & '"');

   Client.Close (Connection);
   Server.Done;
   Net.Shutdown (Listener);

exception
   when E : others =>
      Put_Line ("client error: " & Exceptions.Exception_Information (E));
      Server.Done;
      Net.Shutdown (Listener);
end H2_Client_GoAway;
