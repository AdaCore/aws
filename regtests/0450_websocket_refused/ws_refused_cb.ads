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

with AWS.Net.WebSocket;
with AWS.Response;
with AWS.Status;

package WS_Refused_CB is

   use AWS;

   type Object is new Net.WebSocket.Object with record
      C : Natural := 0;
   end record;

   overriding procedure On_Open (Socket : in out Object; Message : String);

   function Create
     (Socket  : Net.Socket_Access;
      Request : Status.Data) return Net.WebSocket.Object'Class;
   --  Accept the WebSocket

   function Create_Deny
     (Socket  : Net.Socket_Access;
      Request : Status.Data) return Net.WebSocket.Object'Class;
   --  Refuse the WebSocket with an Handshake_Error

   function Create_Raise
     (Socket  : Net.Socket_Access;
      Request : Status.Data) return Net.WebSocket.Object'Class;
   --  Refuse the WebSocket by raising an exception

   function HW_CB (Request : Status.Data) return Response.Data;

   Open_Raise : Boolean := False with Atomic;
   --  Whether On_Open must raise an exception

   Last_UID   : Net.WebSocket.UID := Net.WebSocket.No_UID with Atomic;
   Last_C     : Natural := 0 with Atomic;
   --  Data of last opened WebSocket

end WS_Refused_CB;
