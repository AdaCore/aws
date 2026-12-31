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


with Ada.Containers.Ordered_Maps;

package body Exchange is

   type Rate_Array is array (Currency) of Rate_Value;

   package Receipt_Map is new Ada.Containers.Ordered_Maps (Order_Id, Receipt);

   --  The requests are handled by different tasks, so the data must be
   --  protected.

   protected Office is

      procedure Cancel (Id : Order_Id);

      function Convert
        (Source, Target : Currency; Given : Amount) return Amount;

      procedure Create (Item : Order; Result : out Receipt);

      function Get_Order (Id : Order_Id) return Receipt;

      function Get_Rate (Code : Currency) return Rate_Value;

      function Orders return Receipt_Set.Vector;

      procedure Set_Rate (Code : Currency; Value : Rate_Value);

   private
      Rates    : Rate_Array :=
                   [EUR => 1.0,
                    USD => 1.08,
                    GBP => 0.85,
                    JPY => 160.0,
                    CHF => 0.95];
      --  Fixed values for the demo

      Receipts : Receipt_Map.Map;
      Next     : Order_Id := 1;
   end Office;

   ------------
   -- Cancel --
   ------------

   procedure Cancel (Id : Order_Id) is
   begin
      Office.Cancel (Id);
   end Cancel;

   -------------
   -- Convert --
   -------------

   function Convert
     (Source, Target : Currency; Given : Amount) return Amount
   is (Office.Convert (Source, Target, Given));

   ------------
   -- Create --
   ------------

   function Create (Item : Order) return Receipt is
   begin
      return Result : Receipt do
         Office.Create (Item, Result);
      end return;
   end Create;

   ---------------
   -- Get_Order --
   ---------------

   function Get_Order (Id : Order_Id) return Receipt
   is (Office.Get_Order (Id));

   --------------
   -- Get_Rate --
   --------------

   function Get_Rate (Code : Currency) return Rate
   is (Code, Office.Get_Rate (Code));

   ------------
   -- Office --
   ------------

   protected body Office is

      ------------
      -- Cancel --
      ------------

      procedure Cancel (Id : Order_Id) is
      begin
         if not Receipts.Contains (Id) then
            raise Unknown_Order with "no order" & Id'Image;
         end if;

         Receipts.Delete (Id);
      end Cancel;

      -------------
      -- Convert --
      -------------

      function Convert
        (Source, Target : Currency; Given : Amount) return Amount
      is
         Value  : constant Long_Float :=
                    Long_Float (Given)
                    * Long_Float (Rates (Target))
                    / Long_Float (Rates (Source));
         Result : constant Long_Float :=
                    Long_Float'Rounding (Value * 100.0) / 100.0;
         --  Rounded to the cent
      begin
         if Result > Long_Float (Amount'Last) then
            raise Amount_Error with "the converted amount is too large";
         end if;

         return Amount (Result);
      end Convert;

      ------------
      -- Create --
      ------------

      procedure Create (Item : Order; Result : out Receipt) is
      begin
         Result :=
           (Id       => Next,
            Request  => Item,
            Received => Convert (Item.Source, Item.Target, Item.Given));

         Receipts.Insert (Next, Result);
         Next := @ + 1;
      end Create;

      ---------------
      -- Get_Order --
      ---------------

      function Get_Order (Id : Order_Id) return Receipt is
      begin
         if not Receipts.Contains (Id) then
            raise Unknown_Order with "no order" & Id'Image;
         end if;

         return Receipts (Id);
      end Get_Order;

      --------------
      -- Get_Rate --
      --------------

      function Get_Rate (Code : Currency) return Rate_Value is (Rates (Code));

      ------------
      -- Orders --
      ------------

      function Orders return Receipt_Set.Vector is
      begin
         return Result : Receipt_Set.Vector do
            for R of Receipts loop
               Result.Append (R);
            end loop;
         end return;
      end Orders;

      --------------
      -- Set_Rate --
      --------------

      procedure Set_Rate (Code : Currency; Value : Rate_Value) is
      begin
         Rates (Code) := Value;
      end Set_Rate;

   end Office;

   ------------
   -- Orders --
   ------------

   function Orders return Receipt_Set.Vector is (Office.Orders);

   -----------
   -- Rates --
   -----------

   function Rates return Rate_Set.Vector is
   begin
      return Result : Rate_Set.Vector do
         for C in Currency loop
            Result.Append (Get_Rate (C));
         end loop;
      end return;
   end Rates;

   --------------
   -- Set_Rate --
   --------------

   procedure Set_Rate (Code : Currency; Value : Rate_Value) is
   begin
      Office.Set_Rate (Code, Value);
   end Set_Rate;

end Exchange;
