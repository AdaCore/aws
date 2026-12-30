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

with Points_REST.Server;
with Points_REST.Types;

package body Points is

   use Points_REST.Types;

   function Last_Point return Last_Point_Result;

   function Move
     (From : n1_Point_Type; To : n2_Point_Type; Count : Integer)
      return Move_Result;

   function Sum (Items : n1_Points_Type) return Sum_Result;

   ----------------
   -- Last_Point --
   ----------------

   function Last_Point return Last_Point_Result is ((X => 1, Y => 2));

   ----------
   -- Move --
   ----------

   function Move
     (From : n1_Point_Type; To : n2_Point_Type; Count : Integer)
      return Move_Result is
     ((X => From.X + Float (Count * To.X), Y => From.Y + Float (To.Y)));

   ---------
   -- Sum --
   ---------

   function Sum (Items : n1_Points_Type) return Sum_Result is
      Result : Sum_Result := (0.0, 0.0);
   begin
      for P of Items loop
         Result := (Result.X + P.X, Result.Y + P.Y);
      end loop;

      return Result;
   end Sum;

   function Last_Point_CB is
     new Points_REST.Server.Last_Point_REST (Last_Point);
   function Move_CB is new Points_REST.Server.Move_REST (Move);
   function Sum_CB is new Points_REST.Server.Sum_REST (Sum);

   --------------
   -- Register --
   --------------

   procedure Register
     (Dispatcher : in out AWS.Services.Dispatchers.Route.Handler) is
   begin
      Dispatcher.Register
        ("GET", "/api/last-one", Last_Point_CB'Unrestricted_Access);
      Dispatcher.Register
        ("POST", "/api/move", Move_CB'Unrestricted_Access);
      Dispatcher.Register
        ("POST", "/api/sum", Sum_CB'Unrestricted_Access);
   end Register;

end Points;
