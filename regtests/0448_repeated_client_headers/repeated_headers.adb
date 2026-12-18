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

--  A field name may be repeated in a request (RFC 9110 5.3). The AWS
--  client must send every field of a name repeated in the request headers
--  or in the connection headers, over HTTP/1 and HTTP/2. A request header
--  still takes precedence over a connection header of the same name, and
--  both over the headers set by default by AWS.

with Ada.Characters.Handling;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

procedure Repeated_Headers is

   use Ada;
   use Ada.Strings.Unbounded;

   use AWS;

   function CB (Request : Status.Data) return Response.Data;
   --  Returns the fields of interest received, one per line, in order

   procedure Run (Label : String; Version : HTTP_Protocol);
   --  Send the requests with the given protocol version

   WS  : Server.HTTP;
   CNF : Config.Object;

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      H      : constant Headers.List := Status.Header (Request);
      Result : Unbounded_String;
   begin
      for J in 1 .. H.Count loop
         declare
            Name : constant String :=
                     Characters.Handling.To_Lower (H.Get_Name (N => J));
         begin
            if Name in "accept" | "cookie" | "via" | "x-conn" | "x-req" then
               Append
                 (Result,
                  "   " & Name & ": " & H.Get_Value (N => J) & ASCII.LF);
            end if;
         end;
      end loop;

      return Response.Build (MIME.Text_Plain, To_String (Result));
   end CB;

   ---------
   -- Run --
   ---------

   procedure Run (Label : String; Version : HTTP_Protocol) is
      Conn : Client.HTTP_Connection;
      CH   : Client.Header_List;
      RH   : Client.Header_List;
      R    : Response.Data;
   begin
      Client.Create
        (Conn, Server.Status.Local_URL (WS), HTTP_Version => Version);

      --  Connection headers, Via is also a request header below

      CH.Add ("X-Conn", "c1");
      CH.Add ("Via", "1.1 conn");
      CH.Add ("X-Conn", "c2");
      Client.Set_Headers (Conn, CH);

      --  Request headers, Accept replaces the AWS default value

      RH.Add ("Accept", "text/plain");
      RH.Add ("Cookie", "a=1");
      RH.Add ("Via", "1.0 p1");
      RH.Add ("X-Req", "r1");
      RH.Add ("Accept", "text/html");
      RH.Add ("Cookie", "b=2");
      RH.Add ("Via", "1.1 p2");
      RH.Add ("X-Req", "r2");

      Client.Get (Conn, R, "/get", Headers => RH);
      Text_IO.Put_Line (Label & " GET with request headers");
      Text_IO.Put (Response.Message_Body (R));

      Client.Post (Conn, R, "data", URI => "/post", Headers => RH);
      Text_IO.Put_Line (Label & " POST with request headers");
      Text_IO.Put (Response.Message_Body (R));

      Client.Get (Conn, R, "/conn");
      Text_IO.Put_Line (Label & " GET with connection headers only");
      Text_IO.Put (Response.Message_Body (R));

      Client.Close (Conn);
   end Run;

begin
   Config.Set.Server_Name (CNF, "repeated_headers");
   Config.Set.Server_Host (CNF, "127.0.0.1");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (WS, CB'Unrestricted_Access, CNF);

   Run ("HTTP/1", HTTPv1);
   Run ("HTTP/2", HTTPv2);

   Server.Shutdown (WS);
end Repeated_Headers;
