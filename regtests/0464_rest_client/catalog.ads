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

--  A service using all kinds of parameters and results

with Ada.Calendar;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

with SOAP.Types;

package Catalog is

   use Ada.Strings.Unbounded;

   No_Such_Item : exception;

   type Item_Id is range 1 .. 1_000;

   type Color is (Red, Green, Blue);

   type Point is record
      X, Y : Integer;
   end record;

   package Point_Set is new Ada.Containers.Vectors (Positive, Point);

   package Color_Set is new Ada.Containers.Vectors (Positive, Color);

   type Item is record
      Name    : Unbounded_String;
      Tint    : Color;
      Weight  : Long_Float;
      Big     : SOAP.Types.Unsigned_Long;
      Outline : Point_Set.Vector;
   end record;

   --  Parameters in the URL

   function Get (Id : Item_Id) return Item
     with Annotate => (AWS, REST, "GET /items/{id}");

   function Text (Name : String; Value : String) return String
     with Annotate => (AWS, REST, "GET /a:b/{name}/text");
   --  Return both parameters

   function Scalars
     (B : Boolean;
      C : Character;
      D : Duration;
      F : Float;
      L : SOAP.Types.Long;
      T : Ada.Calendar.Time;
      U : String;
      E : Color) return String
     with Annotate => (AWS, REST, "DELETE /scalars/{e}/{t}");
   --  Return the image of all parameters

   --  Parameters in the body

   function Add (V : Item) return Item_Id
     with Annotate => (AWS, REST, "POST /items");

   procedure Update (Id : Item_Id; V : Item)
     with Annotate => (AWS, REST, "PUT /items/{id}");

   function Move (Id : Item_Id; By : Point) return Point_Set.Vector
     with Annotate => (AWS, REST, "PATCH /items/{id}");

   --  Default route, all kinds of results

   procedure Reset;

   function Colors return Color_Set.Vector;

   function Is_Empty return Boolean;

   function Next (C : Color) return Color;

   function Letter (Rank : Positive) return Character;

   function Noon (T : Ada.Calendar.Time) return Ada.Calendar.Time;

   function Swap (V : Point_Set.Vector) return Point_Set.Vector;

   procedure Fail (Message : String);

end Catalog;
