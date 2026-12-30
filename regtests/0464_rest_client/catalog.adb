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

package body Catalog is

   Items : array (Item_Id range 1 .. 10) of Item;
   Last  : Item_Id'Base := 0;

   procedure Check (Id : Item_Id);
   --  Raises No_Such_Item if there is no item Id

   ---------
   -- Add --
   ---------

   function Add (V : Item) return Item_Id is
   begin
      Last := Last + 1;
      Items (Last) := V;
      return Last;
   end Add;

   -----------
   -- Check --
   -----------

   procedure Check (Id : Item_Id) is
   begin
      if Id > Last then
         raise No_Such_Item with "no item" & Id'Image;
      end if;
   end Check;

   ------------
   -- Colors --
   ------------

   function Colors return Color_Set.Vector is
      use type Color_Set.Vector;
   begin
      return Blue & Red;
   end Colors;

   ----------
   -- Fail --
   ----------

   procedure Fail (Message : String) is
   begin
      raise Constraint_Error with Message;
   end Fail;

   ---------
   -- Get --
   ---------

   function Get (Id : Item_Id) return Item is
   begin
      Check (Id);
      return Items (Id);
   end Get;

   --------------
   -- Is_Empty --
   --------------

   function Is_Empty return Boolean is (Last = 0);

   ------------
   -- Letter --
   ------------

   function Letter (Rank : Positive) return Character is
     (Character'Val (Character'Pos ('a') + Rank - 1));

   ----------
   -- Move --
   ----------

   function Move (Id : Item_Id; By : Point) return Point_Set.Vector is
   begin
      Check (Id);

      for P of Items (Id).Outline loop
         P := (P.X + By.X, P.Y + By.Y);
      end loop;

      return Items (Id).Outline;
   end Move;

   ----------
   -- Next --
   ----------

   function Next (C : Color) return Color is
     (if C = Color'Last then Color'First else Color'Succ (C));

   ----------
   -- Noon --
   ----------

   function Noon (T : Ada.Calendar.Time) return Ada.Calendar.Time is
      use Ada.Calendar;
   begin
      return Time_Of (Year (T), Month (T), Day (T), 43_200.0);
   end Noon;

   -----------
   -- Reset --
   -----------

   procedure Reset is
   begin
      Last := 0;
   end Reset;

   -------------
   -- Scalars --
   -------------

   function Scalars
     (B : Boolean;
      C : Character;
      D : Duration;
      F : Float;
      L : SOAP.Types.Long;
      T : Ada.Calendar.Time;
      U : String;
      E : Color) return String
   is
      use Ada.Calendar;
   begin
      return B'Image & ' ' & C & D'Image & F'Image & L'Image
        & Year (T)'Image & Month (T)'Image & Day (T)'Image
        & ' ' & U & ' ' & E'Image;
   end Scalars;

   ----------
   -- Swap --
   ----------

   function Swap (V : Point_Set.Vector) return Point_Set.Vector is
   begin
      return Result : Point_Set.Vector do
         for P of V loop
            Result.Append (Point'(X => P.Y, Y => P.X));
         end loop;
      end return;
   end Swap;

   ----------
   -- Text --
   ----------

   function Text (Name : String; Value : String) return String is
     ('[' & Name & "] [" & Value & ']');

   ------------
   -- Update --
   ------------

   procedure Update (Id : Item_Id; V : Item) is
   begin
      Check (Id);
      Items (Id) := V;
   end Update;

end Catalog;
