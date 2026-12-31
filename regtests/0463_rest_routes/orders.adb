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

package body Orders is

   package Order_Set is new Ada.Containers.Vectors (Order_Id, Order);

   Set : Order_Set.Vector;

   ---------
   -- Add --
   ---------

   function Add (Item : Order; Id : Order_Id; Count : Positive) return Natural
   is
     (100 * Natural (Id) + 10 * Count + State'Pos (Item.Status));

   ------------
   -- Create --
   ------------

   function Create (Item : Order) return Order_Id is
   begin
      Set.Append (Item);
      return Set.Last_Index;
   end Create;

   ---------
   -- Get --
   ---------

   function Get (Id : Order_Id) return Order is (Set (Id));

   ------------
   -- Latest --
   ------------

   function Latest return Order_Id is (Set.Last_Index);

   ----------
   -- List --
   ----------

   function List (Status : State; Max : Positive) return Id_Set.Vector is
   begin
      return Result : Id_Set.Vector do
         for K in Set.First_Index .. Set.Last_Index loop
            if Set (K).Status = Status
              and then Natural (Result.Length) < Max
            then
               Result.Append (Integer (K));
            end if;
         end loop;
      end return;
   end List;

   ----------
   -- Note --
   ----------

   function Note
     (Text  : String;
      Price : Long_Float;
      Short : Boolean;
      Name  : String;
      Id    : Order_Id) return String
   is ('[' & Text & "]" & Price'Image & ' ' & Short'Image & " [" & Name & ']'
       & Id'Image);

   ----------
   -- Ping --
   ----------

   function Ping return Boolean is (True);

   ------------
   -- Remove --
   ------------

   procedure Remove (Id : Order_Id) is
   begin
      Set.Delete (Id);
   end Remove;

   ------------
   -- Update --
   ------------

   procedure Update (Item : Order; Id : Order_Id) is
   begin
      Set (Id) := Item;
   end Update;

end Orders;
