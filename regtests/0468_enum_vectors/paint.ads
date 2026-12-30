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

package Paint is

   type Color is (Red, Green, Blue);

   package Colors is new Ada.Containers.Vectors (Positive, Color);

   type Picture is record
      Id      : Integer;
      Main    : Color;
      Palette : Colors.Vector;
   end record;

   package Pictures is new Ada.Containers.Vectors (Positive, Picture);

   function Reverse_Order (List : Colors.Vector) return Colors.Vector;

   function Rotate (P : Picture; Others_P : Pictures.Vector) return Picture;

end Paint;
