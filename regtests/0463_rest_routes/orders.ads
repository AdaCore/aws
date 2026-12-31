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

--  A service with REST routes

with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

package Orders is

   use Ada.Strings.Unbounded;

   type Order_Id is range 1 .. 1_000;

   type State is (Pending, Shipped, Delivered);

   type Order is record
      Customer : Unbounded_String;
      Status   : State;
   end record;

   package Id_Set is new Ada.Containers.Vectors (Positive, Integer);

   function Create (Item : Order) return Order_Id
     with Annotate => (AWS, REST, "POST /orders");
   --  Record a new order

   function List (Status : State; Max : Positive) return Id_Set.Vector
     with Annotate => (AWS, REST, "GET /orders");
   --  Return the first Max orders having the given status

   function Latest return Order_Id
     with Annotate => (AWS, REST, "GET /orders/latest");
   --  Return the last order

   function Get (Id : Order_Id) return Order
     with Pre      => Id > 0,
          Annotate => (GNATprove, Always_Return),
          Annotate => (AWS, REST, "GET /orders/{id}");
   --  Return the order Id

   procedure Update (Item : Order; Id : Order_Id)
     with Annotate => (AWS, REST, "PUT /orders/{id}");
   --  Replace the order Id

   function Add (Item : Order; Id : Order_Id; Count : Positive) return Natural
     with Annotate => (AWS, REST, "PATCH /orders/{id}");
   --  With two parameters in the body

   procedure Remove (Id : Order_Id)
     with Annotate => (AWS, REST, "DELETE /orders/{id}");
   --  Remove the order Id

   function Note
     (Text  : String;
      Price : Long_Float;
      Short : Boolean;
      Name  : String;
      Id    : Order_Id) return String
     with Annotate => (AWS, REST, "GET /orders/{Id}/notes/{name}");
   --  Return all the parameters

   function Ping return Boolean;
   --  A routine with the default route

end Orders;
