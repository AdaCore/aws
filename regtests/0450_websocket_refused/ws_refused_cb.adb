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

with AWS.Net.WebSocket.Handshake_Error;

package body WS_Refused_CB is

   ------------
   -- Create --
   ------------

   function Create
     (Socket  : Net.Socket_Access;
      Request : Status.Data) return Net.WebSocket.Object'Class is
   begin
      return Object'
        (Net.WebSocket.Object
           (Net.WebSocket.Create (Socket, Request)) with C => 42);
   end Create;

   -----------------
   -- Create_Deny --
   -----------------

   function Create_Deny
     (Socket  : Net.Socket_Access;
      Request : Status.Data) return Net.WebSocket.Object'Class
   is
      WS : constant Net.WebSocket.Object'Class := Create (Socket, Request);
      pragma Unreferenced (WS);
   begin
      return Net.WebSocket.Handshake_Error.Create
        (Reason_Phrase => "denied");
   end Create_Deny;

   ------------------
   -- Create_Raise --
   ------------------

   function Create_Raise
     (Socket  : Net.Socket_Access;
      Request : Status.Data) return Net.WebSocket.Object'Class
   is
      WS : constant Net.WebSocket.Object'Class := Create (Socket, Request);
   begin
      if WS.URI = "/raise" then
         raise Constraint_Error with "refused";
      end if;

      return WS;
   end Create_Raise;

   -----------
   -- HW_CB --
   -----------

   function HW_CB (Request : Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      return Response.Build ("text/plain", "ok");
   end HW_CB;

   -------------
   -- On_Open --
   -------------

   overriding procedure On_Open (Socket : in out Object; Message : String) is
      pragma Unreferenced (Message);
   begin
      Last_C   := Socket.C;
      Last_UID := Socket.Get_UID;

      if Open_Raise then
         raise Constraint_Error with "open failed";
      end if;
   end On_Open;

end WS_Refused_CB;
