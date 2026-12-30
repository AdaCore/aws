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
with Ada.Strings.Unbounded;

package Items is

   use Ada.Strings.Unbounded;

   --  Vectors whose element is a subtype

   type Color is (Red, Green, Blue);
   subtype Warm is Color range Red .. Green;

   type Number is new Integer range 1 .. 100;
   subtype Low_Number is Number range 1 .. 9;

   type Point is record
      X, Y : Integer;
   end record;

   subtype Location is Point;

   subtype Small is Integer range 1 .. 10;
   subtype Very_Small is Small range 1 .. 5;

   subtype Text is Unbounded_String;

   package Locations is new Ada.Containers.Vectors (Positive, Location);
   package Low_Numbers is new Ada.Containers.Vectors (Positive, Low_Number);
   package Naturals is new Ada.Containers.Vectors (Positive, Natural);
   package Texts is new Ada.Containers.Vectors (Positive, Text);
   package Very_Smalls is new Ada.Containers.Vectors (Positive, Very_Small);
   package Warms is new Ada.Containers.Vectors (Positive, Warm);

   type Item_Set is record
      Loc : Locations.Vector;
      Low : Low_Numbers.Vector;
      Nat : Naturals.Vector;
      Txt : Texts.Vector;
      Ver : Very_Smalls.Vector;
   end record;

   function Count (I : Item_Set) return Integer;
   --  Returns the number of items

end Items;
