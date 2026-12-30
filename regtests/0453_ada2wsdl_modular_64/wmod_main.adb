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

with AWS.Config.Set;
with AWS.Server.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Types;

with WMod;
with WMod_Server;
with WMod_Service.Client;

procedure WMod_Main is

   use AWS;

   WS   : Server.HTTP;
   H    : WMod_Server.Handler;
   Conf : Config.Object := Config.Get_Current;

begin
   H := SOAP.Dispatchers.Callback.Create
     (WMod_Server.HTTP_CB'Access,
      WMod_Server.SOAP_CB'Access,
      WMod_Service.Schema);

   Config.Set.Server_Host (Conf, "localhost");
   Config.Set.Server_Port (Conf, 0);

   Server.Start (WS, H, Conf);

   WMod_Service.Client.Print
     (R        => (V8  => WMod.U8'Last,
                   V16 => WMod.U16'Last,
                   V32 => WMod.U32'Last,
                   V40 => WMod.U40'Last,
                   V64 => WMod.U64'Last,
                   N64 => WMod.D64'Last,
                   S64 => SOAP.Types.Unsigned_Long'Last),
      V        => WMod.U64'Last,
      Endpoint => Server.Status.Local_URL (WS));

   Server.Shutdown (WS);
end WMod_Main;
