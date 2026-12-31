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

pragma Ada_2022;

--  Test the xsi:type attribute of an enumeration, in a name-space which is not
--  the one of the record. The attribute without name-space, as set by previous
--  versions, must also be supported.

with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with SOAP.Message.Payload;
with SOAP.Message.XML;
with SOAP.Parameters;
with SOAP.Types;
with SOAP.WSDL.Schema;

with Api_Service.Types;

procedure Enum_Xsi_Type is

   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use Api_Service.Types;

   use all type N2_Color_Type;
   use type SOAP.Parameters.List;

   Schema : SOAP.WSDL.Schema.Definition renames Api_Service.Schema;

   Pen : constant N1_Pen_Type := (Ink => Green, Size => 12);

   Payload : constant SOAP.Message.Payload.Object :=
               SOAP.Message.Payload.Build
                 ("Next",
                  +SOAP.Types.Object'Class (To_SOAP_Object (Pen, "P")));

   procedure Load
     (Name    : String;
      Message : String;
      Schema  : SOAP.WSDL.Schema.Definition := SOAP.WSDL.Schema.Empty);
   --  Load the message and output the enumeration

   ----------
   -- Load --
   ----------

   procedure Load
     (Name    : String;
      Message : String;
      Schema  : SOAP.WSDL.Schema.Definition := SOAP.WSDL.Schema.Empty)
   is
      XML : aliased String := Message;
      P   : constant SOAP.Types.SOAP_Record :=
              SOAP.Parameters.Get
                (SOAP.Message.Parameters
                   (SOAP.Message.XML.Load_Payload (XML, Schema => Schema)),
                 "P");
      Ink : constant SOAP.Types.Object'Class := SOAP.Types.V (P, "Ink");
   begin
      Put_Line
        (Name & " : "
         & (if Ink in SOAP.Types.SOAP_Enumeration
            then SOAP.Types.V (SOAP.Types.SOAP_Enumeration (Ink))
            else "not an enumeration"));
   end Load;

   Message : constant String :=
               To_String (SOAP.Message.XML.Image (Payload, Schema));
   Pos     : constant Positive :=
               Ada.Strings.Fixed.Index (Message, "<Ink xsi:type=");
   Old     : constant String :=
               Message (Message'First .. Pos + 4)
                 & Message (Pos + 9 .. Message'Last);
   --  Without the xsi: prefix

begin
   for C of Message loop
      if C /= ASCII.CR then
         Put (C);
      end if;
   end loop;

   Load ("schema", Message, Schema);
   Load ("no schema", Message);
   Load ("old, schema", Old, Schema);
   Load ("old, no schema", Old);
end Enum_Xsi_Type;
