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

--  Test the host names accepted by the client for a certificate with wildcards
--  (RFC 9110, 4.3.4), and the security modes using a single version of TLS.
--
--  The certificate is for exact.test, *.wild.test, f*.part.test and *.top

with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.Net.SSL;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure SSL_Wildcard is

   use Ada;
   use Ada.Strings.Unbounded;
   use AWS;

   function "+" (Item : String) return Unbounded_String
     renames To_Unbounded_String;

   function CB (Request : Status.Data) return Response.Data;

   procedure Check
     (Host   : String;
      Mode   : Net.SSL.Method := Net.SSL.TLS_Client;
      Verify : Boolean        := True);
   --  Call the server with this host name, the certificate is checked if
   --  Verify is True.

   procedure Start (Mode : Net.SSL.Method);
   --  Start the server

   WS    : Server.HTTP;

   Hosts : constant array (Positive range <>) of Unbounded_String :=
             [+"exact.test", +"a.wild.test", +"a.b.wild.test", +"wild.test",
              +"foo.part.test", +"foo.top", +"other.test"];

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      return Response.Build ("text/plain", "hello");
   end CB;

   -----------
   -- Check --
   -----------

   procedure Check
     (Host   : String;
      Mode   : Net.SSL.Method := Net.SSL.TLS_Client;
      Verify : Boolean        := True)
   is
      Connect : Client.HTTP_Connection;
      SSL     : Net.SSL.Config;
      Result  : Response.Data;
   begin
      Text_IO.Put (Host & ' ' & Mode'Image & ": ");

      Net.SSL.Initialize
        (SSL,
         Security_Mode       => Mode,
         Trusted_CA_Filename => "ca.crt",
         Check_Certificate   => Verify);

      Client.Create
        (Connect,
         "https://" & Host & ':' & Utils.Image (Server.Status.Port (WS)),
         Retry      => 0,
         SSL_Config => SSL,
         Timeouts   => Client.Timeouts (Each => 10.0));

      Client.Get (Connect, Result, "/");

      --  The message depends on the SSL library, an error of the connection is
      --  reported with a client error.

      Text_IO.Put_Line
        (if Response.Status_Code (Result) in Messages.Success
         then Response.Message_Body (Result)
         else "refused");
   end Check;

   -----------
   -- Start --
   -----------

   procedure Start (Mode : Net.SSL.Method) is
      Conf : Config.Object;
      SSL  : Net.SSL.Config;
   begin
      Text_IO.Put_Line ("Server " & Mode'Image);

      Net.SSL.Initialize
        (SSL,
         Security_Mode      => Mode,
         Server_Certificate => "server.crt",
         Server_Key         => "server.key",
         Check_Certificate  => False);

      Config.Set.Server_Host (Conf, "localhost");
      Config.Set.Server_Port (Conf, 0);
      Config.Set.Security (Conf, True);

      --  There are less lines than connections refused by the client below, so
      --  a refused connection must be closed to release the line.

      Config.Set.Max_Connection (Conf, 2);

      Server.Set_SSL_Config (WS, SSL);
      Server.Start (WS, CB'Unrestricted_Access, Conf);
   end Start;

begin
   for Host of Hosts loop
      Net.Set_Host_Alias (To_String (Host), "localhost");
   end loop;

   Start (Net.SSL.TLS_Server);

   Check ("exact.test");
   Check ("a.wild.test");

   --  A wildcard is for a single component

   Check ("a.b.wild.test");
   Check ("wild.test");

   --  A wildcard must be the full component, and cannot be used for a top
   --  level domain.

   Check ("foo.part.test");
   Check ("foo.top");

   Check ("other.test");

   --  A single version of TLS

   Check ("a.wild.test", Net.SSL.TLSv1_2_Client, Verify => False);

   Server.Shutdown (WS);

   Start (Net.SSL.TLSv1_2_Server);

   Check ("a.wild.test");
   Check ("a.wild.test", Net.SSL.TLSv1_2_Client, Verify => False);

   Server.Shutdown (WS);
end SSL_Wildcard;
