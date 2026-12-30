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

   type Color is (Red, Green, Blue);

   type Number is new Integer range 1 .. 100;

   type Point is record
      X, Y : Integer;
   end record;

   subtype Small is Integer range 1 .. 10;

   package Colors is new Ada.Containers.Vectors (Positive, Color);
   package Numbers is new Ada.Containers.Vectors (Positive, Number);
   package Points is new Ada.Containers.Vectors (Positive, Point);
   package Smalls is new Ada.Containers.Vectors (Positive, Small);
   package Texts is new Ada.Containers.Vectors (Positive, Unbounded_String);

   type Shape is record
      Border : Points.Vector;
   end record;

end Items;
