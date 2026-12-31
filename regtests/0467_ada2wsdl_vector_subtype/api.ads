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

with Items;

package Api is

   --  The vectors are declared in another package

   type Remote is record
      Loc : Items.Locations.Vector;
      Low : Items.Low_Numbers.Vector;
      Nat : Items.Naturals.Vector;
      Txt : Items.Texts.Vector;
      Ver : Items.Very_Smalls.Vector;
      War : Items.Warms.Vector;
   end record;

   function Call (R : Remote) return Integer;

end Api;
