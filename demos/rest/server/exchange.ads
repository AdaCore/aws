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


--  A currency exchange office. This is a standard Ada package, there is
--  nothing about HTTP or JSON here. The annotations are only read by
--  ada2openapi to have the method and the path of each operation.

with Ada.Containers.Vectors;

package Exchange is

   Unknown_Order : exception;
   --  Raised if there is no order with the given number

   Amount_Error : exception;
   --  Raised if the result of a conversion is too large

   type Currency is (EUR, USD, GBP, JPY, CHF);

   type Amount is new Long_Float range 0.0 .. 1.0E9;

   type Rate_Value is new Long_Float range 0.0001 .. 1.0E6;

   type Rate is record
      Code  : Currency;
      Value : Rate_Value;
   end record;
   --  The value of one euro in this currency

   type Order is record
      Source : Currency;
      Target : Currency;
      Given  : Amount;
   end record;
   --  Change the amount given from the source to the target currency

   type Order_Id is range 1 .. 1_000_000;

   type Receipt is record
      Id       : Order_Id;
      Request  : Order;
      Received : Amount;
   end record;

   package Rate_Set is new Ada.Containers.Vectors (Positive, Rate);

   package Receipt_Set is new Ada.Containers.Vectors (Positive, Receipt);

   function Rates return Rate_Set.Vector
     with Annotate => (AWS, REST, "GET /api/rates");
   --  Return the rates of all the currencies

   function Get_Rate (Code : Currency) return Rate
     with Annotate => (AWS, REST, "GET /api/rates/{code}");
   --  Return the rate of a currency

   procedure Set_Rate (Code : Currency; Value : Rate_Value)
     with Annotate => (AWS, REST, "PUT /api/rates/{code}");
   --  Change the rate of a currency

   function Convert
     (Source, Target : Currency; Given : Amount) return Amount
     with Annotate => (AWS, REST, "GET /api/convert/{source}/{target}");
   --  Convert an amount, without recording an order

   function Create (Item : Order) return Receipt
     with Annotate => (AWS, REST, "POST /api/orders");
   --  Record an order and return its receipt

   function Orders return Receipt_Set.Vector
     with Annotate => (AWS, REST, "GET /api/orders");
   --  Return the receipts of all the orders

   function Get_Order (Id : Order_Id) return Receipt
     with Annotate => (AWS, REST, "GET /api/orders/{id}");
   --  Return the receipt of an order

   procedure Cancel (Id : Order_Id)
     with Annotate => (AWS, REST, "DELETE /api/orders/{id}");
   --  Cancel an order

end Exchange;
