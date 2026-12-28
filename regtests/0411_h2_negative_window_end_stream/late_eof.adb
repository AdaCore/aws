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

package body Late_EOF is

   Closed : Boolean := False with Volatile;

   --------------------
   -- Close_Producer --
   --------------------

   procedure Close_Producer is
   begin
      Closed := True;
   end Close_Producer;

   -----------------
   -- End_Of_File --
   -----------------

   overriding function End_Of_File (Resource : Stream_Type) return Boolean is
     (Resource.Read_Done and then Closed);

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Resource : in out Stream_Type;
      Buffer   : out Stream_Element_Array;
      Last     : out Stream_Element_Offset) is
   begin
      if Resource.Read_Done then
         Last := Buffer'First - 1;

      else
         Last := Stream_Element_Offset'Min
                   (Buffer'Last, Buffer'First + Data_Size - 1);
         Buffer (Buffer'First .. Last) := [others => Character'Pos ('x')];
         Resource.Read_Done := True;
      end if;
   end Read;

end Late_EOF;
