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
--  Check the upgrade of an HTTP/1.1 connection to HTTP/2 (RFC 7540 3.2):
--
--  - the request is answered on stream 1 after the 101 answer, the user
--    callback is called once for it;
--  - the 101 answer has only "Upgrade" as Connection option;
--  - a request with a body and a large answer, larger than the stream
--    flow-control window, are supported;
--  - an upgrade without HTTP2-Settings header or HTTP2-Settings connection
--    option is not done, the request is answered with HTTP/1.1
--    (RFC 7540 3.2.1).

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;

procedure H2C_Upgrade is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   HTTP  : AWS.Server.HTTP;
   CNF   : Config.Object := Config.Get_Current;
   Calls : Natural := 0 with Atomic;

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Send
     (Label   : String;
      Request : String;
      Size    : Natural := 0);
   --  Send the HTTP/1.1 request and output the answer, if the connection is
   --  upgraded the answer is read with HTTP/2 on stream 1. Size is the size
   --  of the content of the answer to output its size instead of the
   --  content.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI : constant String := AWS.Status.URI (Request);
   begin
      Calls := Calls + 1;

      if URI = "/large" then
         return Response.Build
           (MIME.Text_Plain, String'(1 .. 100_000 => 'x'));
      else
         return Response.Build
           (MIME.Text_Plain,
            URI & " body="""
            & Translator.To_String (AWS.Status.Binary_Data (Request))
            & """ call" & Calls'Image);
      end if;
   end CB;

   ----------
   -- Send --
   ----------

   procedure Send
     (Label   : String;
      Request : String;
      Size    : Natural := 0)
   is
      use Ada.Strings.Fixed;

      Sock       : Net.Socket_Access := Net.Socket (False);
      Settings   : HTTP2.Connection.Object;
      Upgraded   : Boolean := False;
      Length     : Natural := 0;
      Connection : Natural := 0;
   begin
      Put_Line (Label);

      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Sock.Set_Timeout (5.0);

      Net.Buffered.Put (Sock.all, Request);
      Net.Buffered.Flush (Sock.all);

      --  The HTTP/1.1 answer header

      declare
         Line : constant String := Net.Buffered.Get_Line (Sock.all);
      begin
         Put_Line ("   " & Line (Line'First + 9 .. Line'Last));
         Upgraded := Index (Line, " 101 ") > 0;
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
                  if Name = "Connection" then
                     Connection := Connection + 1;
                     Put_Line ("   Connection: " & Value);
                  elsif Name = "Upgrade" then
                     Put_Line ("   Upgrade: " & Value);
                  elsif Name = "Content-Length" then
                     Length := Natural'Value (Value);
                  end if;
               end;
            end if;
         end;
      end loop;

      if not Upgraded then
         declare
            Content : Stream_Element_Array
                        (1 .. Stream_Element_Offset (Length));
         begin
            Net.Buffered.Read (Sock.all, Content);
            Put_Line ("   " & Translator.To_String (Content));
         end;

      else
         --  The connection preface, then read the answer on stream 1

         Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
         HTTP2.Frame.Settings.Create
           (HTTP2.Frame.Settings.Set'
              [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
           .Send (Sock.all);

         declare
            Received : Natural := 0;
            Content  : Ada.Strings.Unbounded.Unbounded_String;
            Done     : Boolean := False;
         begin
            while not Done loop
               declare
                  Frame : constant HTTP2.Frame.Object'Class :=
                            HTTP2.Frame.Read (Sock.all, Settings);
               begin
                  case Frame.Kind is
                     when K_Settings =>
                        if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                           HTTP2.Frame.Settings.Ack.Send (Sock.all);
                        end if;

                     when K_Headers =>
                        Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

                     when K_Data =>
                        if Frame.Stream_Id = 1 then
                           declare
                              L : constant Natural :=
                                    Natural (Frame.Length);
                           begin
                              Received := Received + L;
                              Ada.Strings.Unbounded.Append
                                (Content,
                                 HTTP2.Frame.Data.Object (Frame).Payload);
                              Done := Frame.Has_Flag
                                        (HTTP2.Frame.End_Stream_Flag);

                              --  Restore the windows

                              if L > 0 and then not Done then
                                 HTTP2.Frame.Window_Update.Create
                                   (0, HTTP2.Frame.Window_Update
                                         .Size_Increment_Type (L))
                                   .Send (Sock.all);
                                 HTTP2.Frame.Window_Update.Create
                                   (1, HTTP2.Frame.Window_Update
                                         .Size_Increment_Type (L))
                                   .Send (Sock.all);
                              end if;
                           end;
                        end if;

                     when K_GoAway =>
                        Put_Line ("   GOAWAY");
                        Done := True;

                     when others =>
                        null;
                  end case;
               end;
            end loop;

            if Size > 0 then
               Put_Line
                 ("   HTTP/2 answer on stream 1 of "
                  & Utils.Image (Received) & " bytes");
            else
               Put_Line
                 ("   HTTP/2 answer on stream 1: "
                  & Ada.Strings.Unbounded.To_String (Content));
            end if;
         end;
      end if;

      if Connection > 1 then
         Put_Line ("   several Connection headers");
      end if;

      Net.Shutdown (Sock.all);
      Net.Free (Sock);

   exception
      when E : Net.Socket_Error =>
         Put_Line ("   socket error: " & Exceptions.Exception_Message (E));
         Net.Free (Sock);
   end Send;

   --  The HTTP2-Settings payload is SETTINGS_MAX_CONCURRENT_STREAMS = 100,
   --  base64url encoded.

   Upgrade : constant String :=
               "Connection: Upgrade, HTTP2-Settings" & CRLF
               & "Upgrade: h2c" & CRLF
               & "HTTP2-Settings: AAMAAABk" & CRLF;

begin
   Config.Set.Server_Name (CNF, "h2c upgrade");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Send
     ("GET request upgraded",
      "GET /get HTTP/1.1" & CRLF & "Host: localhost" & CRLF
      & Upgrade & CRLF);

   Send
     ("POST request with a body upgraded",
      "POST /post HTTP/1.1" & CRLF & "Host: localhost" & CRLF
      & "Content-Type: text/plain" & CRLF & "Content-Length: 5" & CRLF
      & Upgrade & CRLF & "hello");

   Send
     ("GET request upgraded with a large answer",
      "GET /large HTTP/1.1" & CRLF & "Host: localhost" & CRLF
      & Upgrade & CRLF,
      Size => 100_000);

   Send
     ("no HTTP2-Settings header",
      "GET /no_settings HTTP/1.1" & CRLF & "Host: localhost" & CRLF
      & "Connection: Upgrade, HTTP2-Settings" & CRLF
      & "Upgrade: h2c" & CRLF & CRLF);

   Send
     ("no HTTP2-Settings connection option",
      "GET /no_option HTTP/1.1" & CRLF & "Host: localhost" & CRLF
      & "Connection: Upgrade" & CRLF
      & "Upgrade: h2c" & CRLF
      & "HTTP2-Settings: AAMAAABk" & CRLF & CRLF);

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2C_Upgrade;
