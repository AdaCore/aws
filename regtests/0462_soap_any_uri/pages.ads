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

--  A service using URIs, see pages.wsdl for the types

with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

package Pages is

   use Ada.Strings.Unbounded;

   package Links is new Ada.Containers.Vectors (Positive, Unbounded_String);

   type Page is record
      Name  : Unbounded_String;
      Where : Unbounded_String;
      See   : Links.Vector;
   end record;

   function Echo (Item : Page; Base : String) return Page is (Item);
   --  Return Item

end Pages;
