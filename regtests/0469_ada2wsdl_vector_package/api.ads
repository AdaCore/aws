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

with Ada.Containers.Vectors;

with Items;

package Api is

   --  Vectors of this package with elements declared in another one

   package Shapes is new Ada.Containers.Vectors (Positive, Items.Shape);

   use Items;

   package Used_Numbers is new Ada.Containers.Vectors (Positive, Number);

   --  Vectors declared in another package

   type Drawing is record
      Palette : Items.Colors.Vector;
      Names   : Items.Texts.Vector;
   end record;

   function Bounds (S : Shapes.Vector) return Items.Points.Vector;

   function Count
     (D : Drawing;
      N : Items.Numbers.Vector;
      S : Items.Smalls.Vector;
      U : Used_Numbers.Vector) return Integer;

end Api;
