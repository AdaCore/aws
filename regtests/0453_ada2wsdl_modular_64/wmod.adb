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

with Ada.Text_IO;

package body WMod is

   -----------
   -- Print --
   -----------

   procedure Print (R : Rec; V : U64) is
      use Ada;
   begin
      Text_IO.Put_Line ("V8 " & R.V8'Image);
      Text_IO.Put_Line ("V16" & R.V16'Image);
      Text_IO.Put_Line ("V32" & R.V32'Image);
      Text_IO.Put_Line ("V40" & R.V40'Image);
      Text_IO.Put_Line ("V64" & R.V64'Image);
      Text_IO.Put_Line ("N64" & R.N64'Image);
      Text_IO.Put_Line ("S64" & R.S64'Image);
      Text_IO.Put_Line ("V  " & V'Image);
   end Print;

end WMod;
