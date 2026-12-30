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
--  the same with HTTP/1 and HTTP/2 (RFC 3986, 2.4 and 3.4)

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.MIME;
with AWS.Parameters;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

procedure URI_Decoding is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   WS  : Server.HTTP;
   CNF : Config.Object;

   function CB (Request : Status.Data) return Response.Data;

   procedure Test (Target : String);
   --  Request Target with HTTP/1 and HTTP/2

   procedure Test_URL (Path : String);
   --  As above but with the path given in the URL and not as a target

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
   begin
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

   --------------
   -- Test_URL --
   --------------

   procedure Test_URL (Path : String) is
   begin
      Put_Line ("URL " & Path);

      for Version in HTTPv1 .. HTTPv2 loop
         Put_Line
           (Response.Message_Body
              (Client.Get
                 (Server.Status.Local_URL (WS) & Path,
                  Timeouts     => Client.Timeouts (Each => 10.0),
                  HTTP_Version => Version)));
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

   Server.Shutdown (WS);

exception
   when E : others =>
      Put_Line ("Main task " & Exceptions.Exception_Information (E));
      Server.Shutdown (WS);
end URI_Decoding;
