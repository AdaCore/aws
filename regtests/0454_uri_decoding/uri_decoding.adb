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

pragma Ada_2022;

--  Test that the path of a request is decoded only once and that the URI is
--  the same with HTTP/1 and HTTP/2 (RFC 3986, 2.4 and 3.4). Also test that
--  the client sends the path as given in the URL, and uses the full request
--  target for the Digest authentication (RFC 7616, 3.4).

with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Digest;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Parameters;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure URI_Decoding is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   WS  : Server.HTTP;
   CNF : Config.Object;

   function CB (Request : Status.Data) return Response.Data;

   procedure Test (Target : String);
   --  Request Target with HTTP/1 and HTTP/2

   procedure Test_Digest (Path : String);
   --  Digest authentication with the path given in the URL

   procedure Test_Digest_Target (Path : String; URI : String := "");
   --  Check the Digest authentication against the request target as received,
   --  for Path given in the URL and URI given to the request.

   procedure Test_Sent (Host, Path : String; Proxy : Boolean := False);
   --  Output the request target sent by the client for Path given in the URL

   procedure Test_URL (Path : String; Redirection : Boolean := False);
   --  As Test but with the path given in the URL and not as a target

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      use type Messages.Status_Code;

      URI : constant String := Status.URI (Request);
      SC  : Messages.Status_Code;
   begin
      if URI = "/moved" then
         return Response.Moved ("/a%2541%3Fb?q=c%2541");

      elsif URI = "/moved_abs" then
         return Response.Moved
           (Server.Status.Local_URL (WS) & "/a%2541%3Fb?q=c%2541");

      elsif Utils.Match (URI, "/auth/") then
         if Status.Authorization_Name (Request) = "" then
            return Response.Authenticate ("realm", Response.Digest);
         end if;

         SC := Status.Check_Digest (Request, "pwd");

         if SC /= Messages.S200 then
            return Response.Build
              (MIME.Text_Plain, "digest error " & Messages.Image (SC), SC);
         end if;
      end if;

      return Response.Build
        (MIME.Text_Plain,
         Status.HTTP_Version (Request)
         & " uri=[" & Status.URI (Request)
         & "] query=[" & Parameters.URI_Format (Status.Parameters (Request))
         & "] q=[" & Status.Parameter (Request, "q") & ']');
   end CB;

   ----------
   -- Test --
   ----------

   procedure Test (Target : String) is
   begin
      Put_Line (Target);

      for Version in HTTPv1 .. HTTPv2 loop
         declare
            Connection : Client.HTTP_Connection;
            R          : Response.Data;
         begin
            Client.Create
              (Connection, Server.Status.Local_URL (WS),
               Timeouts     => Client.Timeouts (Each => 10.0),
               HTTP_Version => Version);
            Client.Get (Connection, R, Target);
            Put_Line (Response.Message_Body (R));
            Client.Close (Connection);
         end;
      end loop;
   end Test;

   -----------------
   -- Test_Digest --
   -----------------

   procedure Test_Digest (Path : String) is
   begin
      Put_Line ("digest " & Path);

      for Version in HTTPv1 .. HTTPv2 loop
         declare
            Connection : Client.HTTP_Connection;
            R          : Response.Data;
         begin
            Client.Create
              (Connection, Server.Status.Local_URL (WS) & Path,
               Timeouts     => Client.Timeouts (Each => 10.0),
               HTTP_Version => Version);
            Client.Set_WWW_Authentication
              (Connection, "user", "pwd", Client.Digest);
            Client.Get (Connection, R);
            Put_Line (Response.Message_Body (R));
            Client.Close (Connection);
         end;
      end loop;
   end Test_Digest;

   ------------------------
   -- Test_Digest_Target --
   ------------------------

   procedure Test_Digest_Target (Path : String; URI : String := "") is

      Listener : Net.Socket_Access := Net.Socket (Security => False);

      function Check (Target, Authorization : String) return String;
      --  Returns the status of the Authorization header for Target

      -----------
      -- Check --
      -----------

      function Check (Target, Authorization : String) return String is
         Response : constant String :=
                      AWS.Digest.Create
                        (Username => "user",
                         Realm    => "realm",
                         Password => "pwd",
                         Nonce    => "abc",
                         Method   => "GET",
                         URI      => Target);
      begin
         if Strings.Fixed.Index
           (Authorization, "uri=""" & Target & """") = 0
         then
            return "wrong uri " & Authorization;
         elsif Strings.Fixed.Index
           (Authorization, "response=""" & Response & """") = 0
         then
            return "wrong response " & Authorization;
         else
            return "OK";
         end if;
      end Check;

   begin
      Listener.Set_Timeout (10.0);
      Listener.Bind (0, "127.0.0.1");
      Listener.Listen;

      declare
         task Peer;
         --  Ask for the authentication, then check it

         ----------
         -- Peer --
         ----------

         task body Peer is
            Sock : Net.Socket_Access;
         begin
            for Authenticated in Boolean loop
               Sock := Net.Socket (Security => False);
               Listener.Accept_Socket (Sock.all);
               Sock.Set_Timeout (10.0);

               declare
                  Line   : constant String :=
                             Net.Buffered.Get_Line (Sock.all);
                  Target : constant String :=
                             Line (Line'First + 4 .. Line'Last - 9);
                  --  Without the method and the HTTP version
                  Auth   : Unbounded_String;
               begin
                  loop
                     declare
                        Header : constant String :=
                                   Net.Buffered.Get_Line (Sock.all);
                     begin
                        exit when Header = "";

                        if Utils.Match (Header, "Authorization:") then
                           Auth := To_Unbounded_String (Header);
                        end if;
                     end;
                  end loop;

                  declare
                     Content : constant String :=
                                 (if Authenticated
                                  then Target & ' '
                                       & Check (Target, To_String (Auth))
                                  else "");
                  begin
                     if Authenticated then
                        Net.Buffered.Put_Line (Sock.all, "HTTP/1.1 200 OK");
                     else
                        Net.Buffered.Put_Line
                          (Sock.all, "HTTP/1.1 401 Unauthorized");
                        Net.Buffered.Put_Line
                          (Sock.all,
                           "WWW-Authenticate: Digest realm=""realm"","
                           & " nonce=""abc""");
                     end if;

                     Net.Buffered.Put_Line
                       (Sock.all, "Content-Length:" & Content'Length'Image);
                     Net.Buffered.Put_Line (Sock.all, "Connection: close");
                     Net.Buffered.New_Line (Sock.all);
                     Net.Buffered.Put (Sock.all, Content);
                     Net.Buffered.Flush (Sock.all);
                  end;
               end;

               Net.Buffered.Shutdown (Sock.all);
               Net.Free (Sock);
            end loop;
         exception
            when E : others =>
               Put_Line ("Peer " & Exceptions.Exception_Information (E));
               Net.Free (Sock);
         end Peer;

         Connection : Client.HTTP_Connection;
         R          : Response.Data;
      begin
         Put_Line
           ("digest target " & Path & (if URI = "" then "" else " " & URI));

         Client.Create
           (Connection,
            "http://127.0.0.1:" & Utils.Image (Listener.Get_Port) & Path,
            Timeouts => Client.Timeouts (Each => 10.0));
         Client.Set_WWW_Authentication
           (Connection, "user", "pwd", Client.Digest);
         Client.Get (Connection, R, URI);
         Put_Line (Response.Message_Body (R));
         Client.Close (Connection);
      end;

      Listener.Shutdown;
      Net.Free (Listener);
   end Test_Digest_Target;

   ---------------
   -- Test_Sent --
   ---------------

   procedure Test_Sent (Host, Path : String; Proxy : Boolean := False) is

      Listener : Net.Socket_Access := Net.Socket (Security => False);

   begin
      Listener.Set_Timeout (10.0);
      Listener.Bind (0, "127.0.0.1");
      Listener.Listen;

      declare
         Local : constant String :=
                   "127.0.0.1:" & Utils.Image (Listener.Get_Port);

         task Peer;
         --  Accept a single request and answer with its request line

         ----------
         -- Peer --
         ----------

         task body Peer is
            Sock : Net.Socket_Access := Net.Socket (Security => False);
         begin
            Listener.Accept_Socket (Sock.all);
            Sock.Set_Timeout (10.0);

            declare
               Line : constant String := Net.Buffered.Get_Line (Sock.all);
            begin
               loop
                  exit when Net.Buffered.Get_Line (Sock.all) = "";
               end loop;

               Net.Buffered.Put_Line (Sock.all, "HTTP/1.1 200 OK");
               Net.Buffered.Put_Line
                 (Sock.all, "Content-Length:" & Line'Length'Image);
               Net.Buffered.Put_Line (Sock.all, "Connection: close");
               Net.Buffered.New_Line (Sock.all);
               Net.Buffered.Put (Sock.all, Line);
               Net.Buffered.Flush (Sock.all);
            end;

            Net.Buffered.Shutdown (Sock.all);
            Net.Free (Sock);
         exception
            when E : others =>
               Put_Line ("Peer " & Exceptions.Exception_Information (E));
               Net.Free (Sock);
         end Peer;

      begin
         Put_Line ("sent " & Host & Path & (if Proxy then " proxy" else ""));
         Put_Line
           (Response.Message_Body
              (Client.Get
                 ("http://" & (if Proxy then Host else Local) & Path,
                  Proxy    =>
                    (if Proxy then "http://" & Local else Client.No_Data),
                  Timeouts => Client.Timeouts (Each => 10.0))));
      end;

      Listener.Shutdown;
      Net.Free (Listener);
   end Test_Sent;

   --------------
   -- Test_URL --
   --------------

   procedure Test_URL (Path : String; Redirection : Boolean := False) is
   begin
      Put_Line ("URL " & Path);

      for Version in HTTPv1 .. HTTPv2 loop
         Put_Line
           (Response.Message_Body
              (Client.Get
                 (Server.Status.Local_URL (WS) & Path,
                  Timeouts           => Client.Timeouts (Each => 10.0),
                  Follow_Redirection => Redirection,
                  HTTP_Version       => Version)));
      end loop;
   end Test_URL;

begin
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (WS, CB'Unrestricted_Access, CNF);

   --  Encoded percent

   Test ("/%2541");
   Test ("/%252e%252e/a");
   Test ("/50%25");

   --  Plus and space, a plus is a space only in the query

   Test ("/a+b");
   Test ("/a%2Bb");
   Test ("/a%20b");
   Test ("/a b?q=c d");
   Test ("/a+b?q=c+d%2Be");

   --  Encoded delimiters

   Test ("/a%3Fb");
   Test ("/a%3fb");
   Test ("/a%3Fb?q=c");
   Test ("/a%3Fq=b?q=c%3Fd");
   Test ("/a%23b?q=c");

   --  Path in the URL

   Test_URL ("/a+b");
   Test_URL ("/a b");
   Test_URL ("/a%20b?q=c d");
   Test_URL ("/a%2541");
   Test_URL ("/a%3Fb%23c?q=d%2541");
   Test_URL ("?q=c");

   Test_URL ("/moved", Redirection => True);
   Test_URL ("/moved_abs", Redirection => True);

   Test_Digest ("/auth/a%2541%3Fb?q=c");

   Test_Digest_Target ("/a%2Fb");
   Test_Digest_Target ("/a b?q=c d&r=%2541");
   Test_Digest_Target ("?q=c");
   Test_Digest_Target ("", "/a b?q=c d&r=%2541");

   --  Request target sent

   Test_Sent ("", "");
   Test_Sent ("", "/a%2Fb%2Bc%2541%C3%A9 d+e?q=f g#h");
   Test_Sent ("", "?q=/c");
   Test_Sent ("www.host.com:8080", "/a%2Fb c?q=d#e", Proxy => True);
   Test_Sent ("user:pwd@www.host.com", "#e/f", Proxy => True);

   Server.Shutdown (WS);

exception
   when E : others =>
      Put_Line ("Main task " & Exceptions.Exception_Information (E));
      Server.Shutdown (WS);
end URI_Decoding;
