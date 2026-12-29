------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                        Copyright (C) 2026, AdaCore                       --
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

--  Shows what can be done with the Web Blocks and the declarative attributes.
--  No JavaScript framework is used.

with Ada.Calendar.Formatting;
with Ada.Calendar.Time_Zones;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Net.WebSocket.Registry.Control;
with AWS.Server.Status;
with AWS.Templates;

with Web_Callbacks;

procedure Web_Block_Data is

   use Ada;
   use AWS;

   HTTP : Server.HTTP;
   Conf : Config.Object := Config.Get_Current;

   task Clock is
      entry Start;
      entry Stop;
   end Clock;
   --  Send the time to all the opened pages

   -----------
   -- Clock --
   -----------

   task body Clock is
      Pages : constant Net.WebSocket.Registry.Recipient :=
                Net.WebSocket.Registry.Create (URI => "/clock");
   begin
      accept Start;

      loop
         select
            accept Stop;
            exit;
         or
            delay 1.0;
            Net.WebSocket.Registry.Send
              (Pages,
               String'(Templates.Parse
                 ("r_clock.txml",
                  [1 => Templates.Assoc
                          ("TIME",
                           Calendar.Formatting.Image
                             (Calendar.Clock,
                              Time_Zone =>
                                Calendar.Time_Zones.UTC_Time_Offset))])));
         end select;
      end loop;
   end Clock;

begin
   Web_Callbacks.Register;

   Net.WebSocket.Registry.Control.Start;
   Net.WebSocket.Registry.Register ("/clock", Net.WebSocket.Create'Access);

   Config.Set.Reuse_Address (Conf, True);

   Server.Start (HTTP, Web_Callbacks.Main'Access, Conf);
   Clock.Start;

   Text_IO.Put_Line
     ("Connect to " & Server.Status.Local_URL (HTTP)
      & ", press Q to terminate.");

   Server.Wait (Server.Q_Key_Pressed);

   Clock.Stop;
   Server.Shutdown (HTTP);
end Web_Block_Data;
