------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                       Copyright (C) 2026, AdaCore                        --
--                                                                          --
--  This library is free software;  you can redistribute it and/or modify   --
--  it under terms of the  GNU General Public License  as published by the  --
--  Free Software  Foundation;  either version 3,  or (at your  option) any --
--  later version. This library is distributed in the hope that it will be  --
--  useful, but WITHOUT ANY WARRANTY;  without even the implied warranty of --
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                    --
--                                                                          --
--  As a special exception under Section 7 of GPL version 3, you are        --
--  granted additional permissions described in the GCC Runtime Library     --
--  Exception, version 3.1, as published by the Free Software Foundation.   --
--                                                                          --
--  You should have received a copy of the GNU General Public License and   --
--  a copy of the GCC Runtime Library Exception along with this program;    --
--  see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see   --
--  <http://www.gnu.org/licenses/>.                                         --
--                                                                          --
--  As a special exception, if other files instantiate generics from this   --
--  unit, or you link this unit with other files to produce an executable,  --
--  this  unit  does not  by itself cause  the resulting executable to be   --
--  covered by the GNU General Public License. This exception does not      --
--  however invalidate any other reasons why the executable file  might be  --
--  covered by the  GNU Public License.                                     --
------------------------------------------------------------------------------

pragma Ada_2022;

with Ada.Strings.UTF_Encoding.Strings;
with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;

with GNATCOLL.JSON;

package body AWS.Response.Problem is

   function To_UTF_8 (Str : String) return String;
   --  Returns Str if it is encoded in UTF-8, otherwise convert it from Latin-1

   -----------
   -- Build --
   -----------

   function Build
     (Status_Code : Messages.Status_Code;
      Detail      : String := "";
      Title       : String := "";
      Type_URI    : String := "";
      Instance    : String := "") return Data
   is
      Object : constant GNATCOLL.JSON.JSON_Value :=
                 GNATCOLL.JSON.Create_Object;

      procedure Set (Name, Value : String);
      --  Set the member Name if Value is not empty

      ---------
      -- Set --
      ---------

      procedure Set (Name, Value : String) is
      begin
         if Value /= "" then
            Object.Set_Field (Name, To_UTF_8 (Value));
         end if;
      end Set;

   begin
      Set ("type", Type_URI);
      Set ("title",
           (if Title = ""
            then Messages.Reason_Phrase (Status_Code)
            else Title));
      Object.Set_Field
        ("status", Integer'Value (Messages.Image (Status_Code)));
      Set ("detail", Detail);
      Set ("instance", Instance);

      return Response.Build
        (Content_Type => MIME.Application_Problem_JSON,
         Message_Body => String'(Object.Write),
         Status_Code  => Status_Code);
   end Build;

   --------------
   -- To_UTF_8 --
   --------------

   function To_UTF_8 (Str : String) return String is
      use Ada.Strings;
   begin
      declare
         Unused : constant Wide_Wide_String :=
                    UTF_Encoding.Wide_Wide_Strings.Decode (Str);
      begin
         return Str;
      end;
   exception
      when UTF_Encoding.Encoding_Error =>
         return UTF_Encoding.Strings.Encode (Str);
   end To_UTF_8;

end AWS.Response.Problem;
