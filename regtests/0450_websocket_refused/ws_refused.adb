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

--  Check that a refused WebSocket does not release the socket which is still
--  owned by the HTTP server and is not kept in the registry.

with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Net.WebSocket.Registry.Control;
with AWS.Server.Status;

with WS_Refused_CB;

procedure WS_Refused is

   use Ada;
   use AWS;

   procedure Try (URI : String);
   --  Open and close a WebSocket on the given URI

   procedure Wait_Unregistered;
   --  Wait for the last opened WebSocket to be out of the registry

   WS   : Server.HTTP;
   CNF  : Config.Object;
   Keep : Net.WebSocket.Object;

   ---------
   -- Try --
   ---------

   procedure Try (URI : String) is
      C : Net.WebSocket.Object;
   begin
      Net.WebSocket.Connect (C, Server.Status.Local_URL (WS) & URI);
      Text_IO.Put_Line (URI & " accepted");
      C.Close ("");
      Wait_Unregistered;
   exception
      when Client.Protocol_Error =>
         Text_IO.Put_Line (URI & " refused");
   end Try;

   -----------------------
   -- Wait_Unregistered --
   -----------------------

   procedure Wait_Unregistered is
      use type Net.WebSocket.UID;
   begin
      for K in 1 .. 50 loop
         exit when WS_Refused_CB.Last_UID /= Net.WebSocket.No_UID
           and then not Net.WebSocket.Registry.Is_Registered
                          (WS_Refused_CB.Last_UID);
         delay 0.1;
      end loop;

      Text_IO.Put_Line
        ("registered: "
         & Net.WebSocket.Registry.Is_Registered
             (WS_Refused_CB.Last_UID)'Image
         & ", user's data:" & WS_Refused_CB.Last_C'Image);
      WS_Refused_CB.Last_UID := Net.WebSocket.No_UID;
   end Wait_Unregistered;

begin
   Config.Set.Server_Host (CNF, "127.0.0.1");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Max_WebSocket (1);

   Server.Start (WS, Config => CNF, Callback => WS_Refused_CB.HW_CB'Access);
   Net.WebSocket.Registry.Control.Start;

   Net.WebSocket.Registry.Register ("/echo", WS_Refused_CB.Create'Access);
   Net.WebSocket.Registry.Register
     ("/deny", WS_Refused_CB.Create_Deny'Access);
   Net.WebSocket.Registry.Register
     ("/raise", WS_Refused_CB.Create_Raise'Access);

   Text_IO.Put_Line ("- refused by constructor");
   Try ("/deny");
   Try ("/raise");
   Try ("/echo");

   Text_IO.Put_Line ("- exception in On_Open");
   WS_Refused_CB.Open_Raise := True;
   Try ("/echo");
   WS_Refused_CB.Open_Raise := False;
   Try ("/echo");

   Text_IO.Put_Line ("- too many WebSocket");
   Net.WebSocket.Connect (Keep, Server.Status.Local_URL (WS) & "/echo");
   Try ("/echo");
   Try ("/echo");
   Keep.Close ("");
   Wait_Unregistered;
   Try ("/echo");

   Net.WebSocket.Registry.Control.Shutdown;
   Server.Shutdown (WS);
end WS_Refused;
