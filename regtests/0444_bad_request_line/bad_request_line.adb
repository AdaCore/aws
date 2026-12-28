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
--  Check that the Content-Length header of an HTTP/1.1 request is strictly

--  Check the answer to an invalid request line on a plain socket when HTTP/2
--  is activated. An HTTP/1 client must get a 400 status (RFC 9112 3), a line
--  which is not an HTTP/1 one may be an invalid HTTP/2 connection preface and
--  must get a connection error of type PROTOCOL_ERROR (RFC 7540 3.5). When
--  HTTP/2 is not activated, a 400 status is always sent.

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.GoAway;

procedure Bad_Request_Line is

   use Ada;
   use Ada.Text_IO;
   use AWS;
   use all type HTTP2.Frame.Kind_Type;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   HTTP_2 : AWS.Server.HTTP;
   --  Server with HTTP/2 activated
   HTTP_1 : AWS.Server.HTTP;
   --  Server with HTTP/2 not activated

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Send (Server : AWS.Server.HTTP; Label, Line : String);
   --  Send the request line and output the answer

   procedure Start (Server : in out AWS.Server.HTTP; HTTP2 : Boolean);
   --  Start a server

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build (MIME.Text_Plain, "hello");
   end CB;

   ----------
   -- Send --
   ----------

   procedure Send (Server : AWS.Server.HTTP; Label, Line : String) is
      Sock : Net.Socket_Access := Net.Socket (False);
   begin
      Put_Line (Label);

      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (Server)),
         AWS.Server.Status.Port (Server));
      Sock.Set_Timeout (5.0);

      Net.Buffered.Put
        (Sock.all, Line & CRLF & "Host: localhost" & CRLF & CRLF);
      Net.Buffered.Flush (Sock.all);

      if Net.Buffered.Peek_Char (Sock.all) = 'H' then
         --  An HTTP/1 answer

         declare
            Status : constant String := Net.Buffered.Get_Line (Sock.all);
         begin
            Put_Line
              ("   HTTP/1 " & Status (Status'First + 9 .. Status'First + 11));
         end;

      else
         declare
            Settings : aliased HTTP2.Connection.Object;
            Frame    : constant HTTP2.Frame.Object'Class :=
                         HTTP2.Frame.Read (Sock.all, Settings);
         begin
            if Frame.Kind = K_GoAway then
               Put_Line
                 ("   HTTP/2 GOAWAY "
                  & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
            else
               Put_Line ("   HTTP/2 " & Frame.Kind'Image);
            end if;
         end;
      end if;

      Net.Shutdown (Sock.all);
      Net.Free (Sock);

   exception
      when Net.Socket_Error =>
         Put_Line ("   no answer");
         Net.Free (Sock);
   end Send;

   -----------
   -- Start --
   -----------

   procedure Start (Server : in out AWS.Server.HTTP; HTTP2 : Boolean) is
      CNF : Config.Object := Config.Get_Current;
   begin
      Config.Set.Server_Name (CNF, "Bad request line");
      Config.Set.Server_Host (CNF, "localhost");
      Config.Set.Server_Port (CNF, 0);
      Config.Set.HTTP2_Activated (CNF, HTTP2);

      AWS.Server.Start (Server, CB'Unrestricted_Access, CNF);
   end Start;

begin
   Start (HTTP_2, HTTP2 => True);
   Start (HTTP_1, HTTP2 => False);

   Put_Line ("HTTP/2 activated");
   Send (HTTP_2, "request line without target", "GET HTTP/1.1");
   Send (HTTP_2, "HTTP/1.0 request line without target", "GET HTTP/1.0");
   Send (HTTP_2, "invalid connection preface", "INVALID CONNECTION PREFACE");
   Send (HTTP_2, "valid request line", "GET / HTTP/1.1");

   Put_Line ("HTTP/2 not activated");
   Send (HTTP_1, "request line without target", "GET HTTP/1.1");
   Send (HTTP_1, "invalid connection preface", "INVALID CONNECTION PREFACE");

   AWS.Server.Shutdown (HTTP_2);
   AWS.Server.Shutdown (HTTP_1);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP_2);
      AWS.Server.Shutdown (HTTP_1);
end Bad_Request_Line;
