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
--  Check the decoding of a body with the chunked transfer coding (RFC 9112
--  7.1) by the server and the client:
--
--  - the chunk extensions are ignored (RFC 9112 7.1.1);
--  - the trailer section after the last chunk is read (RFC 9112 7.1.2), the
--    next message on the connection must be read after it;
--  - the chunk size must be an hexadecimal number and the chunk data must be
--    followed by CRLF, otherwise the server answers with a 400 status and
--    closes the connection.

with Ada.Characters.Handling;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

procedure Chunked_Body is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   TE : constant String := "Transfer-Encoding: chunked" & CRLF;

   procedure Test_Client;
   --  Check the client with a minimal server sending a chunked body with
   --  extensions and trailers, then a second answer on the connection.

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;
   Sock : Net.Socket_Access;

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Open;
   --  Open a connection to the server

   procedure Close;
   --  Close the connection

   procedure Send
     (Label   : String;
      Headers : String;
      Content : String;
      Version : String := "HTTP/1.1");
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

   procedure Send
     (Label   : String;
      Headers : String;
      Content : String;
      Version : String := "HTTP/1.1") is
   begin
      Put_Line (Label);
      Open;

      Net.Buffered.Put
        (Sock.all,
         "POST /first " & Version & CRLF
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

   -----------------
   -- Test_Client --
   -----------------

   procedure Test_Client is

      Listener : Net.Socket_Type'Class := Net.Socket (False);

      task Server is
         entry Start;
      end Server;

      task body Server is
         Sock : Net.Socket_Type'Class := Net.Socket (False);

         procedure Read_Request;
         --  Read a request header

         ------------------
         -- Read_Request --
         ------------------

         procedure Read_Request is
         begin
            while Net.Buffered.Get_Line (Sock) /= "" loop
               null;
            end loop;
         end Read_Request;

      begin
         accept Start;

         Listener.Accept_Socket (Sock);
         Sock.Set_Timeout (5.0);

         Read_Request;

         Net.Buffered.Put
           (Sock,
            "HTTP/1.1 200 OK" & CRLF
            & "Content-Type: text/plain" & CRLF
            & "Transfer-Encoding: Chunked" & CRLF & CRLF
            & "5;name=value" & CRLF & "hello" & CRLF
            & "0" & CRLF & "X-Trailer: value" & CRLF & CRLF);
         Net.Buffered.Flush (Sock);

         Read_Request;

         Net.Buffered.Put
           (Sock,
            "HTTP/1.1 200 OK" & CRLF
            & "Content-Type: text/plain" & CRLF
            & "Content-Length: 5" & CRLF & CRLF
            & "world");
         Net.Buffered.Flush (Sock);

         --  Wait for the client to close the connection

         begin
            Read_Request;
         exception
            when Net.Socket_Error =>
               null;
         end;

         Net.Shutdown (Sock);

      exception
         when E : others =>
            Put_Line ("server error: " & Exceptions.Exception_Message (E));
      end Server;

      Connection : Client.HTTP_Connection;
      Result     : Response.Data;

   begin
      Put_Line ("client, chunked answer with extensions and trailers");

      Listener.Bind (0, "127.0.0.1");
      Listener.Listen;

      Server.Start;

      Client.Create
        (Connection,
         "http://127.0.0.1:" & Utils.Image (Listener.Get_Port),
         Timeouts => Client.Timeouts (Each => 5.0));

      for K in 1 .. 2 loop
         Client.Get (Connection, Result, URI => "/");

         Put_Line
           ("   " & Messages.Image (Response.Status_Code (Result))
            & " """ & Response.Message_Body (Result) & '"');
      end loop;

      Client.Close (Connection);
      Net.Shutdown (Listener);

   exception
      when E : others =>
         Put_Line ("client error: " & Exceptions.Exception_Message (E));
         Client.Close (Connection);
         Net.Shutdown (Listener);
   end Test_Client;

begin
   Config.Set.Server_Name (CNF, "Chunked body");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Send
     ("chunk extensions", TE,
      "5;name=value" & CRLF & "hello" & CRLF
      & "0;last" & CRLF & CRLF);
   Send
     ("trailer section", TE,
      "5" & CRLF & "hello" & CRLF & "0" & CRLF
      & "X-Trailer: value" & CRLF & "X-Other: other" & CRLF & CRLF);
   Send
     ("several chunks", TE,
      "2" & CRLF & "he" & CRLF & "3 ;ext" & CRLF & "llo" & CRLF
      & "0" & CRLF & CRLF);
   Send
     ("chunk data longer than the chunk size", TE,
      "3" & CRLF & "hello" & CRLF & "0" & CRLF & CRLF);
   Send
     ("invalid chunk size", TE,
      "zz" & CRLF & "hello" & CRLF & "0" & CRLF & CRLF);
   Send
     ("chunk size with underscore", TE,
      "0_5" & CRLF & "hello" & CRLF & "0" & CRLF & CRLF);
   Send
     ("chunk size with a sign", TE,
      "+5" & CRLF & "hello" & CRLF & "0" & CRLF & CRLF);

   Test_Client;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end Chunked_Body;
