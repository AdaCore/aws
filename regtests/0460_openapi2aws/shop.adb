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

package body Shop is

   package Order_Set is new Ada.Containers.Vectors (Order_Id, Order);

   Orders : Order_Set.Vector;

   procedure Check (Id : Order_Id);
   --  Raises Unknown_Order if there is no such order

   -----------
   -- Check --
   -----------

   procedure Check (Id : Order_Id) is
   begin
      if Id not in Orders.First_Index .. Orders.Last_Index then
         raise Unknown_Order with "no order" & Id'Image;
      end if;
   end Check;

   -----------
   -- Count --
   -----------

   function Count return Natural is (Natural (Orders.Length));

   ------------
   -- Create --
   ------------

   function Create (Item : Order) return Order_Id is
   begin
      Orders.Append (Item);
      return Orders.Last_Index;
   end Create;

   --------------
   -- Discount --
   --------------

   function Discount (Price : Natural; Rate : Percent) return Natural is
     (Price - Price * Natural (Rate) / 100);

   ----------
   -- Echo --
   ----------

   function Echo
     (Item : Values; Data : SOAP.Utils.SOAP_Base64) return Values is (Item);

   ---------
   -- Get --
   ---------

   function Get (Id : Order_Id) return Order is
   begin
      Check (Id);
      return Orders (Id);
   end Get;

   ----------
   -- Next --
   ----------

   function Next (Status : State) return State is (State'Succ (Status));

   ------------
   -- Remove --
   ------------

   procedure Remove (Id : Order_Id) is
   begin
      Check (Id);
      Orders.Delete (Id);
   end Remove;

   -----------
   -- Reset --
   -----------

   procedure Reset is
   begin
      Orders.Clear;
   end Reset;

end Shop;
