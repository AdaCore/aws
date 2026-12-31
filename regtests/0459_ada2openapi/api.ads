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

with Ada.Calendar;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

with SOAP.Types;
with SOAP.Utils;

with API_Types;

package API is

   use Ada.Strings.Unbounded;

   type Percent is range 0 .. 100;

   type Half is new Percent range 0 .. 50;

   type Ratio is digits 6 range -1.5 .. 1.5;

   type Color is (Red, Green, Blue);

   subtype Code is String (1 .. 4);

   type Triple is array (1 .. 3) of Integer;

   type Names is array (Positive range <>) of Unbounded_String;

   type Names_Access is access Names;

   type Point is record
      X, Y : Integer;
   end record;

   package Points is new Ada.Containers.Vectors (Positive, Point);

   type Problem is record
      Reason : Unbounded_String;
      Level  : Character;
   end record;

   type Simple is record
      I1 : Integer;
      I2 : Natural;
      I3 : Positive;
      I4 : SOAP.Types.Long;
      I5 : SOAP.Types.Short;
      I6 : SOAP.Types.Byte;
      I7 : SOAP.Types.Big_Integer;
      F1 : Float;
      F2 : Long_Float;
      F3 : SOAP.Types.Decimal;
      B  : Boolean;
      D1 : Ada.Calendar.Time;
      D2 : SOAP.Types.Local_Date;
      D3 : SOAP.Types.Local_Time;
      D4 : Duration;
      U  : SOAP.Types.Any_URI;
   end record;

   function Echo (Item : Simple) return Simple;
   --  Return Item. This is the description of the routine, it is on several
   --  lines and has "quotes" and a \.

   function Plus (Value : Natural; Rate : Half) return Percent;
   --  Add Rate to Value

   function Move
     (From : Point; To : API_Types.Point; Way : Points.Vector) return Ratio;

   procedure Paint (C : Color; Id : Code; Where : Triple);
   --  Paint the points

   --  using the given color

   function Decode (Data : SOAP.Utils.SOAP_Base64) return String;

   function Last_Problem return Problem;
   --  Return the last problem, if any.

   procedure Reset;
   --
   --  Reset the service
   --
   --  All points are lost.

end API;
