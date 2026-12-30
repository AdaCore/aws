------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                        Copyright (C) 2026, AdaCore                       --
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

--  Check that an expired context is not returned, even if the database has
--  not been cleaned since.

with Ada.Text_IO;

with AWS.Config;
with AWS.Services.Web_Block.Context;

procedure WB_Context_Expired is

   use Ada;
   use AWS;

   package WBC renames Services.Web_Block.Context;

   procedure Output (Name : String; CID : WBC.Id);
   --  Output the status of the context and its value

   ------------
   -- Output --
   ------------

   procedure Output (Name : String; CID : WBC.Id) is
   begin
      Text_IO.Put_Line
        (Name & ": " & Boolean'Image (WBC.Exist (CID))
         & " '" & WBC.Get (CID).Get_Value ("NAME") & ''');
   end Output;

   C   : WBC.Object;
   CID : WBC.Id;

begin
   Config.Load_Config;

   C.Set_Value ("NAME", "VALUE");
   CID := C.Register;
   Output ("registered", CID);

   --  No context is registered after the delay, so there is no cleanup

   delay 2.0;
   Output ("expired", CID);

   CID := C.Register;
   Output ("registered again", CID);
end WB_Context_Expired;
