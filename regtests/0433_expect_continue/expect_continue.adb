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
--  Check the handling of the 100-continue expectation (RFC 9110 10.1.1):
--
--  - the expectation is case-insensitive;
--  - it is ignored for an HTTP/1.0 request, no 100 (Continue) answer must
--    be sent;
--  - when the server answers without reading the body, the connection is
--    closed after the answer as the client can send the body anyway.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

procedure Expect_Continue is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;
   Sock : Net.Socket_Access;

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Open;
   procedure Close;

   procedure Send (Data : String);
   --  Send data to the server

   procedure Read_Answer;
   --  Read and output an answer

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      if not AWS.Status.Is_Body_Uploaded (Request) then
         return Response.Build
           (MIME.Text_Plain, "body not read", Messages.S413);
      else
         return Response.Build
           (MIME.Text_Plain,
            "received """
            & Translator.To_String (AWS.Status.Binary_Data (Request)) & '"');
      end if;
   end CB;

   -----------
   -- Close --
   -----------

   procedure Close is
   begin
      Net.Shutdown (Sock.all);
      Net.Free (Sock);
   end Close;

   ----------
   -- Open --
   ----------

   procedure Open is
   begin
      Sock := Net.Socket (False);
      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Sock.Set_Timeout (3.0);
   end Open;

   ----------
   -- Send --
   ----------

   procedure Send (Data : String) is
   begin
      Net.Buffered.Put (Sock.all, Data);
      Net.Buffered.Flush (Sock.all);
   end Send;

   -----------------
   -- Read_Answer --
   -----------------

   procedure Read_Answer is
      use Ada.Strings.Fixed;
      Length : Natural := 0;
   begin
      declare
         Line : constant String := Net.Buffered.Get_Line (Sock.all);
      begin
         Put ("   " & Line (Line'First + 9 .. Line'Last));
      end;

      loop
         declare
            Line : constant String := Net.Buffered.Get_Line (Sock.all);
            Sep  : constant Natural := Index (Line, ":");
         begin
            exit when Line = "";

            if Sep > 0 then
               declare
                  Name  : constant String := Line (Line'First .. Sep - 1);
                  Value : constant String :=
                            Trim (Line (Sep + 1 .. Line'Last), Strings.Both);
               begin
                  if Name = "Content-Length" then
                     Length := Natural'Value (Value);
                  elsif Name = "Connection" then
                     Text_IO.Put (" [" & Value & "]");
                  end if;
               end;
            end if;
         end;
      end loop;

      if Length > 0 then
         declare
            Content : Stream_Element_Array
                        (1 .. Stream_Element_Offset (Length));
         begin
            Net.Buffered.Read (Sock.all, Content);
            Text_IO.Put (" " & Translator.To_String (Content));
         end;
      end if;

      New_Line;

   exception
      when Net.Socket_Error =>
         Put_Line ("   connection closed");
   end Read_Answer;

begin
   Config.Set.Server_Name (CNF, "Expect continue");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, 100);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Put_Line ("100-Continue expectation, mixed case");
   Open;
   Send ("POST /a HTTP/1.1" & CRLF & "Host: localhost" & CRLF
        & "Content-Type: text/plain" & CRLF
        & "Content-Length: 5" & CRLF
        & "Expect: 100-Continue" & CRLF & CRLF);
   Read_Answer;
   Send ("hello");
   Read_Answer;
   Close;

   Put_Line ("100-continue expectation with HTTP/1.0");
   Open;
   Send ("POST /b HTTP/1.0" & CRLF & "Host: localhost" & CRLF
        & "Content-Type: text/plain" & CRLF
        & "Content-Length: 5" & CRLF
        & "Expect: 100-continue" & CRLF & CRLF & "hello");
   Read_Answer;
   Close;

   Put_Line ("100-continue expectation, body not read by the server");
   Open;
   Send ("POST /c HTTP/1.1" & CRLF & "Host: localhost" & CRLF
        & "Content-Type: text/plain" & CRLF
        & "Content-Length: 200" & CRLF
        & "Expect: 100-continue" & CRLF & CRLF);
   Read_Answer;

   --  The body is sent anyway, then another request

   begin
      Send (String'(1 .. 200 => 'x'));
      Send ("GET /d HTTP/1.1" & CRLF & "Host: localhost" & CRLF & CRLF);
      Read_Answer;
   exception
      when Net.Socket_Error =>
         Put_Line ("   connection closed");
   end;

   Close;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end Expect_Continue;
