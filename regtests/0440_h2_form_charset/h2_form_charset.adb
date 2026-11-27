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
--  Check that the parameters of a form are decoded when its content type
--  has parameters, for example a charset, with HTTP/1.1 and HTTP/2.

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure H2_Form_Charset is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build
        (MIME.Text_Plain,
         "a=" & AWS.Status.Parameter (Request, "a")
         & " b=" & AWS.Status.Parameter (Request, "b"));
   end CB;

   Connection : Client.HTTP_Connection;
   Result     : Response.Data;

begin
   Config.Set.Server_Name (CNF, "H2 form charset");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   for P in HTTP_Protocol loop
      Client.Create
        (Connection,
         "http://localhost:" & Utils.Image (AWS.Server.Status.Port (HTTP)),
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => P);

      for K in 1 .. 2 loop
         declare
            CT : constant String :=
                   MIME.Application_Form_Data
                   & (if K = 1 then "" else "; charset=UTF-8");
         begin
            Client.Post (Connection, Result, "a=1&b=2", CT, "/form");
            Put_Line
              ((if P = HTTPv1 then "HTTP/1.1 " else "HTTP/2 ")
               & CT & ": " & Response.Message_Body (Result));
         end;
      end loop;

      Client.Close (Connection);
   end loop;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Form_Charset;
