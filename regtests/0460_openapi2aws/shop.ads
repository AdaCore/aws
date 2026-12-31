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

with SOAP.Types;
with SOAP.Utils;

package Shop is

   use Ada.Strings.Unbounded;

   Unknown_Order : exception;

   type Order_Id is range 1 .. 1_000_000;

   type Percent is range 0 .. 100;

   type State is (Pending, Shipped, Delivered);

   type Line is record
      Product  : Unbounded_String;
      Quantity : Positive;
   end record;

   package Line_Set is new Ada.Containers.Vectors (Positive, Line);

   package Code_Set is new Ada.Containers.Vectors (Positive, Integer);

   type Order is record
      Customer : Unbounded_String;
      Status   : State;
      Serial   : SOAP.Types.Unsigned_Long;
      Lines    : Line_Set.Vector;
      Codes    : Code_Set.Vector;
   end record;

   type Values is record
      L : SOAP.Types.Long;
      S : SOAP.Types.Short;
      B : SOAP.Types.Unsigned_Byte;
      F : Long_Float;
      T : Boolean;
      C : Character;
      D : SOAP.Types.Local_Date;
   end record;

   function Create (Item : Order) return Order_Id;
   --  Record a new order

   function Get (Id : Order_Id) return Order;
   --  Return the order Id

   procedure Remove (Id : Order_Id);
   --  Remove the order Id

   function Discount (Price : Natural; Rate : Percent) return Natural;
   --  Return the new price

   function Echo (Item : Values; Data : SOAP.Utils.SOAP_Base64) return Values;
   --  Return Item

   function Count return Natural;
   --  Return the number of orders

   function Next (Status : State) return State;
   --  Return the next state

   procedure Reset;
   --  Remove all orders

end Shop;
