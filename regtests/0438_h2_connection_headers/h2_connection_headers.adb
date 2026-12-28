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
--  Check that the connection specific headers are not sent with HTTP/2 (RFC
--  7540 8.1.2.2 and RFC 9113 8.2.2), by the server when set in an answer
--  and by the client when given as request headers. Such a request would be
--  malformed and refused by the server.

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure H2_Connection_Headers is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   Names : constant array (1 .. 6) of access constant String :=
             [new String'("connection"), new String'("keep-alive"),
              new String'("proxy-connection"),
              new String'("transfer-encoding"), new String'("upgrade"),
              new String'("x-other")];

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      List : constant AWS.Headers.List := AWS.Status.Header (Request);
   begin
      return R : Response.Data :=
        Response.Build
          (MIME.Text_Plain,
           "request headers:"
           & (if List.Exist ("connection") then " connection" else "")
           & (if List.Exist ("upgrade") then " upgrade" else "")
           & (if List.Exist ("x-other") then " x-other" else ""))
      do
         Response.Set.Add_Header (R, "Connection", "close");
         Response.Set.Add_Header (R, "Keep-Alive", "timeout=5");
         Response.Set.Add_Header (R, "Proxy-Connection", "close");
         Response.Set.Add_Header (R, "Transfer-Encoding", "chunked");
         Response.Set.Add_Header (R, "Upgrade", "websocket");
         Response.Set.Add_Header (R, "X-Other", "value");
      end return;
   end CB;

   Connection : Client.HTTP_Connection;
   Result     : Response.Data;
   List       : Client.Header_List;

begin
   Config.Set.Server_Name (CNF, "H2 connection headers");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Client.Create
     (Connection,
      "http://localhost:" & Utils.Image (AWS.Server.Status.Port (HTTP)),
      Timeouts     => Client.Timeouts (Each => 5.0),
      HTTP_Version => HTTPv2);

   List.Add ("Connection", "keep-alive");
   List.Add ("Upgrade", "websocket");
   List.Add ("X-Other", "value");

   Client.Get (Connection, Result, "/", Headers => List);

   Put_Line (Response.Message_Body (Result));
   Put ("answer headers:");

   for N of Names loop
      if Response.Has_Header (Result, N.all) then
         Put (" " & N.all);
      end if;
   end loop;

   New_Line;

   Client.Close (Connection);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      Client.Close (Connection);
      AWS.Server.Shutdown (HTTP);
end H2_Connection_Headers;
