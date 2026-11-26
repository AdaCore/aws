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
--  validated (RFC 9110 8.6 and RFC 9112 6.3). Its value must be a number, a
--  list of the same number is accepted. Any other value makes the message
--  framing invalid, the server must answer with a 400 status and close the
--  connection, otherwise a different interpretation of the length by an
--  intermediary could be used to smuggle a request.

with Ada.Characters.Handling;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

procedure Content_Length_Framing is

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
   --  Open a connection to the server

   procedure Close;
   --  Close the connection

   procedure Send (Label, Headers : String; Content : String := "hello");
   --  Send a POST request with the given headers and content then read the
   --  answer. If the connection is kept, a second request is sent on it.

   procedure Read_Answer;
   --  Read and output an answer

   Closed : Boolean;
   --  Set if the server has answered with "Connection: close"

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build
        (MIME.Text_Plain,
         AWS.Status.URI (Request) & " received "
         & Utils.Image (Natural (AWS.Status.Binary_Size (Request)))
         & " bytes """
         & Translator.To_String (AWS.Status.Binary_Data (Request)) & '"');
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
      Sock.Set_Timeout (5.0);
   end Open;

   -----------------
   -- Read_Answer --
   -----------------

   procedure Read_Answer is
      use Ada.Characters.Handling;
      use Ada.Strings.Fixed;

      Status : constant String := Net.Buffered.Get_Line (Sock.all);
      Length : Natural := 0;
   begin
      Closed := False;

      loop
         declare
            Line : constant String := Net.Buffered.Get_Line (Sock.all);
            Sep  : constant Natural := Index (Line, ":");
         begin
            exit when Line = "";

            if Sep > 0 then
               declare
                  Name  : constant String :=
                            To_Lower (Line (Line'First .. Sep - 1));
                  Value : constant String :=
                            Trim (Line (Sep + 1 .. Line'Last), Strings.Both);
               begin
                  if Name = "content-length" then
                     Length := Natural'Value (Value);
                  elsif Name = "connection" then
                     Closed := To_Lower (Value) = "close";
                  end if;
               end;
            end if;
         end;
      end loop;

      declare
         Content : Stream_Element_Array
                     (1 .. Stream_Element_Offset (Length));
      begin
         Net.Buffered.Read (Sock.all, Content);

         Put ("   " & Status (Status'First + 9 .. Status'First + 11));

         if Status (Status'First + 9) = '2' then
            Put (" " & Translator.To_String (Content));
         end if;

         if Closed then
            Put (" (connection closed)");
         end if;

         New_Line;
      end;

   exception
      when Net.Socket_Error =>
         Put_Line ("   no answer");
         Closed := True;
   end Read_Answer;

   ----------
   -- Send --
   ----------

   procedure Send (Label, Headers : String; Content : String := "hello") is
   begin
      Put_Line (Label);
      Open;

      Net.Buffered.Put
        (Sock.all,
         "POST /first HTTP/1.1" & CRLF
         & "Host: localhost" & CRLF
         & "Content-Type: text/plain" & CRLF
         & Headers & CRLF & Content);
      Net.Buffered.Flush (Sock.all);

      Read_Answer;

      if not Closed then
         --  The connection is kept, the next request must be read after
         --  the body of the first one.

         Net.Buffered.Put
           (Sock.all,
            "GET /second HTTP/1.1" & CRLF & "Host: localhost" & CRLF & CRLF);
         Net.Buffered.Flush (Sock.all);

         Read_Answer;
      end if;

      Close;
   end Send;

begin
   Config.Set.Server_Name (CNF, "Content-Length framing");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Send ("valid length", "Content-Length: 5" & CRLF);
   Send ("list of the same length", "Content-Length: 5, 5" & CRLF);
   Send
     ("headers with the same length",
      "Content-Length: 5" & CRLF & "Content-Length: 5" & CRLF);
   Send
     ("headers with different lengths",
      "Content-Length: 5" & CRLF & "Content-Length: 6" & CRLF);
   Send ("list of different lengths", "Content-Length: 5, 6" & CRLF);
   Send ("not a number", "Content-Length: abc" & CRLF);
   Send ("negative number", "Content-Length: -5" & CRLF);
   Send ("number with a sign", "Content-Length: +5" & CRLF);
   Send ("number with underscore", "Content-Length: 0_5" & CRLF);
   Send ("based number", "Content-Length: 10#5#" & CRLF);
   Send ("number with exponent", "Content-Length: 5E0" & CRLF);
   Send ("empty value", "Content-Length: " & CRLF, Content => "");

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end Content_Length_Framing;
