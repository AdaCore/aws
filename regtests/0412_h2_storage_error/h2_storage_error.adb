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

--  Check that a Storage_Error raised by the user callback of an HTTP/2
--  request is reported as a server failure (500) and not as an upload size
--  limit error (413), which is a client error (RFC 9110 15.5.14 and 15.6.1).
--  The server must still answer the next requests.

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

procedure H2_Storage_Error is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI : constant String := AWS.Status.URI (Request);
   begin
      Put_Line ("   callback " & URI);

      if URI = "/fail" then
         raise Storage_Error with "allocation failure in the callback";
      end if;

      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   ----------
   -- Call --
   ----------

   procedure Call (Path : String) is
      R : constant Response.Data :=
            Client.Get
              (AWS.Server.Status.Local_URL (HTTP) & Path,
               HTTP_Version => HTTPv2);
   begin
      Put_Line ("request " & Path);
      Put_Line ("   status=" & Response.Status_Code (R)'Image);
   end Call;

begin
   Config.Set.Server_Name (CNF, "H2 storage error");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Call ("/fail");
   Call ("/ok");

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Storage_Error;
