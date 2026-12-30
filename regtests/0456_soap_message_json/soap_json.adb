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

with Ada.Calendar.Formatting;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with SOAP.Message.JSON;
with SOAP.Message.Payload;
with SOAP.Message.Response;
with SOAP.Message.XML;
with SOAP.Parameters;
with SOAP.Types;
with SOAP.WSDL.Schema;

with Orders.Types;
with urn.naws.Orders.Payment_Type_Pkg;
with urn.naws.Orders.State_Type_Pkg;

procedure SOAP_JSON is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;

   use SOAP;

   use type Calendar.Time;
   use type Orders.Types.Order_Type;
   use type SOAP.Parameters.List;

   package JSON renames SOAP.Message.JSON;
   package Payment renames urn.naws.Orders.Payment_Type_Pkg;
   package State renames urn.naws.Orders.State_Type_Pkg;

   Schema : WSDL.Schema.Definition;
   --  Hand-coded schema with all scalar types for procedure P

   procedure Add (Name, T_Name : String);
   --  Add a parameter in Schema

   procedure Title (Str : String);

   function Load (Name, Value : String) return Types.Object'Class is
     (JSON.Load (Value, Name, "P", Schema));

   function Printable (Str : String) return String;
   --  Str with the non ASCII characters as [code]

   procedure Error (Label : String; E : Exceptions.Exception_Occurrence);
   --  Output the error, without the text coming from the JSON parser

   procedure Check (Name, Value : String);
   --  Decode a value and encode it back

   procedure Check_Call
     (Label, Value : String;
      Schema       : WSDL.Schema.Definition := SOAP_JSON.Schema);
   --  Decode the parameters of procedure P and encode them back

   procedure Check_Order (Label, Value : String);
   --  Decode the parameters of Store, convert to the Ada record and encode it

   function Get_Order
     (P : Message.Payload.Object) return Orders.Types.Order_Type
   is (Orders.Types.To_Order_Type
         (SOAP.Parameters.Argument (Message.Parameters (P), "Item")));

   function To_Payload
     (O : Orders.Types.Order_Type) return Message.Payload.Object
   is (Message.Payload.Build
         ("Store", +Orders.Types.To_SOAP_Object (O, "Item")));

   ---------
   -- Add --
   ---------

   procedure Add (Name, T_Name : String) is
   begin
      Schema.Insert ("P." & Name & "@is_a", T_Name);
   end Add;

   -----------
   -- Check --
   -----------

   procedure Check (Name, Value : String) is
   begin
      declare
         O : constant Types.Object'Class := Load (Name, Value);
      begin
         Put_Line
           (Name & ' ' & Printable (Value)
            & " -> " & Printable (JSON.Image (O))
            & " (" & Types.Type_Name (O) & ')');
      end;
   exception
      when E : others =>
         Error (Name & ' ' & Printable (Value), E);
   end Check;

   ----------------
   -- Check_Call --
   ----------------

   procedure Check_Call
     (Label, Value : String;
      Schema       : WSDL.Schema.Definition := SOAP_JSON.Schema) is
   begin
      Put_Line
        (Label & " -> "
         & JSON.Image (JSON.Load_Payload (Value, "P", Schema)));
   exception
      when E : others =>
         Error (Label, E);
   end Check_Call;

   -----------------
   -- Check_Order --
   -----------------

   procedure Check_Order (Label, Value : String) is
   begin
      Put_Line
        (Label & " -> "
         & JSON.Image
             (To_Payload
                (Get_Order
                   (JSON.Load_Payload (Value, "Store", Orders.Schema)))));
   exception
      when E : JSON.Data_Error =>
         Error (Label, E);
      when others =>
         --  The value has the right type but is rejected by the Ada type
         Put_Line (Label & " -> rejected by the conversion to Ada");
   end Check_Order;

   -----------
   -- Error --
   -----------

   procedure Error (Label : String; E : Exceptions.Exception_Occurrence) is
      Message : constant String := Exceptions.Exception_Message (E);
      Parser  : constant String := "invalid JSON, ";
   begin
      Put_Line
        (Label & " -> " & Exceptions.Exception_Name (E) & ": "
         & (if Strings.Fixed.Index (Message, Parser) = Message'First
            then "invalid JSON"
            else Message));
   end Error;

   ---------------
   -- Printable --
   ---------------

   function Printable (Str : String) return String is
      Result : Unbounded_String;
   begin
      for C of Str loop
         if C in ' ' .. '~' then
            Append (Result, C);
         else
            Append
              (Result,
               '['
               & Strings.Fixed.Trim
                   (Character'Pos (C)'Image, Strings.Both)
               & ']');
         end if;
      end loop;

      return To_String (Result);
   end Printable;

   -----------
   -- Title --
   -----------

   procedure Title (Str : String) is
   begin
      New_Line;
      Put_Line ("== " & Str);
   end Title;

   procedure Test_Scalars;
   procedure Test_Floats;
   procedure Test_Strings;
   procedure Test_Times;
   procedure Test_Structure;
   procedure Test_Untyped;
   procedure Test_Generated;
   procedure Test_Generated_Errors;
   procedure Test_XML;

   -----------------
   -- Test_Floats --
   -----------------

   procedure Test_Floats is

      procedure Round_Trip (V : Long_Float);
      procedure Round_Trip (V : Float);

      procedure No_JSON (Label : String; O : Types.Object'Class);
      --  Check that O can't be encoded

      -------------
      -- No_JSON --
      -------------

      procedure No_JSON (Label : String; O : Types.Object'Class) is
      begin
         Put_Line (Label & " -> " & JSON.Image (O));
      exception
         when E : others =>
            Error (Label, E);
      end No_JSON;

      ----------------
      -- Round_Trip --
      ----------------

      procedure Round_Trip (V : Long_Float) is
         S : constant String := JSON.Image (Types.D (V, "Double"));
      begin
         Put_Line
           ("double " & S & ' '
            & Boolean'(Types.Get (Load ("Double", S)) = V)'Image);
      end Round_Trip;

      procedure Round_Trip (V : Float) is
         S : constant String := JSON.Image (Types.F (V, "Float"));
      begin
         Put_Line
           ("float " & S & ' '
            & Boolean'(Types.Get (Load ("Float", S)) = V)'Image);
      end Round_Trip;

      Zero  : Float := 0.0 with Volatile;
      LZero : Long_Float := 0.0 with Volatile;

   begin
      Title ("floating point numbers");

      Round_Trip (Long_Float'(0.0));
      Round_Trip (Long_Float'(-1.5));
      Round_Trip (Long_Float'(0.1));
      Round_Trip (Long_Float'(0.30000000000000004));
      Round_Trip (Long_Float'(1.0 / 3.0));
      Round_Trip (Long_Float'Last);
      Round_Trip (Long_Float'First);
      Round_Trip (Long_Float'(Long_Float'Model_Small));
      Round_Trip (Float'(0.1));
      Round_Trip (Float'(1.0 / 3.0));
      Round_Trip (Float'Last);
      Round_Trip (Float'(Float'Model_Small));

      --  RFC 8259, 6: no representation for infinity and NaN

      declare
         pragma Suppress (All_Checks);
      begin
         No_JSON ("double +inf", Types.D (1.0 / LZero, "Double"));
         No_JSON ("double -inf", Types.D (-1.0 / LZero, "Double"));
         No_JSON ("double nan", Types.D (LZero / LZero, "Double"));
         No_JSON ("float +inf", Types.F (1.0 / Zero, "Float"));
         No_JSON ("float nan", Types.F (Zero / Zero, "Float"));
      end;
   end Test_Floats;

   --------------------
   -- Test_Generated --
   --------------------

   procedure Test_Generated is
      use Orders.Types;
      use type Types.Unsigned_Long;

      O : Order_Type;
   begin
      Title ("generated types");

      O.Id := 12;
      O.Customer := To_Unbounded_String ("Ada ""L"" " & Character'Val (233));
      O.Status := State.Shipped;
      O.Serial := Types.Unsigned_Long'Last;
      O.Paid := (Payment.C2, 10.5);
      O.Load := (3, To_Unbounded_String ("kg"));
      O.Lines.Append (Line_Type'(To_Unbounded_String ("nut"), 10));
      O.Lines.Append (Line_Type'(To_Unbounded_String ("bolt"), 20));
      O.Codes.Append (7);
      O.Codes.Append (-8);
      O.Priority.Append (1);
      O.Notes.Append (To_Unbounded_String ("only one"));
      O.Tags.Append
        (Tag_Type'(To_Unbounded_String ("k"), To_Unbounded_String ("v")));

      declare
         Img : constant String := JSON.Image (To_Payload (O));
         P   : constant Message.Payload.Object :=
                 JSON.Load_Payload (Img, "Store", Orders.Schema);
      begin
         Put_Line (Printable (Img));
         Put_Line ("procedure " & Message.Payload.Procedure_Name (P));
         Put_Line ("same record " & Boolean'(Get_Order (P) = O)'Image);
      end;

      --  Fields in any order, optional ones absent or null

      Check_Order
        ("minimal",
         "{""Item"":{""Codes"":[],""Lines"":[],""Load"":{""unit"":""g"","
         & """attribute_value"":1},""Paid"":{""Card"":""x""},"
         & """Serial"":18446744073709551615,""Status"":""Pending"","
         & """Customer"":"""",""Id"":1}}");

      Check_Order
        ("null and empty options",
         "{""Item"":{""Codes"":[1,2,3],""Lines"":[],""Load"":{""unit"":""g"","
         & """attribute_value"":1},""Paid"":{""Card"":""x""},""Tags"":[],"
         & """Serial"":1,""Status"":""Pending"",""Priority"":null,"
         & """Notes"":null,""Customer"":""c"",""Id"":1}}");

      Check_Order
        ("options as array or single value, unknown fields",
         "{""New"":[{""a"":[]}],""Item"":{""Codes"":[],""Lines"":[],"
         & """More"":{""x"":[1,{""y"":null}]},"
         & """Load"":{""unit"":""g"",""attribute_value"":1},"
         & """Paid"":{""Cash"":2},""Tags"":[{""Value"":""1"",""Key"":""a""},"
         & "{""Key"":""b"",""Value"":""2""}],"
         & """Serial"":1,""Status"":""Pending"",""Priority"":[4],"
         & """Notes"":[""a"",""b""],""Customer"":""c"",""Id"":1}}");

      --  Response

      declare
         R : constant Message.Response.Object :=
               JSON.Load_Response
                 ("{""Result"":77}", "Store", Orders.Schema);
      begin
         Put_Line
           ("response " & Message.Wrapper_Name (R) & ' ' & JSON.Image (R)
            & Integer'(SOAP.Parameters.Get
                         (Message.Parameters (R), "Result"))'Image);
      end;

      --  A value which is not into an object

      Put_Line
        ("value "
         & Integer'(Types.Get
                      (JSON.Load
                         ("78", "Result", "StoreResponse",
                          Orders.Schema)))'Image);
   end Test_Generated;

   ---------------------------
   -- Test_Generated_Errors --
   ---------------------------

   procedure Test_Generated_Errors is

      procedure Check_Field (Label, Field : String);
      --  Check an order with a wrong value for Field

      -----------------
      -- Check_Field --
      -----------------

      procedure Check_Field (Label, Field : String) is
         Name   : constant String :=
                    Field (Field'First
                           .. Strings.Fixed.Index (Field, ":") - 1);
         Result : Unbounded_String := To_Unbounded_String (Field);

         procedure Add (Name, Value : String);

         ---------
         -- Add --
         ---------

         procedure Add (Name, Value : String) is
         begin
            if '"' & Name & '"' /= Check_Field.Name then
               Append (Result, ",""" & Name & """:" & Value);
            end if;
         end Add;

      begin
         Add ("Id", "1");
         Add ("Customer", """c""");
         Add ("Status", """Pending""");
         Add ("Serial", "1");
         Add ("Paid", "{""Card"":""x""}");
         Add ("Load", "{""attribute_value"":1,""unit"":""g""}");
         Add ("Lines", "[]");
         Add ("Codes", "[]");
         Check_Order (Label, "{""Item"":{" & To_String (Result) & "}}");
      end Check_Field;

   begin
      Title ("generated types, errors");

      Check_Field ("no error", """Id"":1000");
      Check_Field ("string for integer", """Id"":""1""");
      Check_Field ("wrong enumeration", """Status"":""Lost""");
      Check_Field ("negative unsigned", """Serial"":-1");
      Check_Field ("2**64", """Serial"":18446744073709551616");
      Check_Field ("record is an array", """Paid"":[]");
      Check_Field ("record is a string", """Paid"":""x""");
      Check_Field ("array is a record", """Lines"":{}");
      Check_Field ("null in an array", """Lines"":[null]");
      Check_Field ("wrong item", """Lines"":[1]");
      Check_Field ("nested", """Lines"":[{""Product"":1,""Quantity"":1}]");
      Check_Field ("null in a set", """Notes"":[""a"",null]");
      Check_Field ("array for a scalar", """Customer"":[""c""]");
      Check_Field ("duplicate field", """Customer"":""a"",""Customer"":""b""");

      Check_Field ("out of range", """Id"":1001");
      Check_Field ("null for a mandatory field", """Customer"":null");
      Check_Order ("missing fields", "{""Item"":{""Id"":1}}");
      Check_Order ("missing parameter", "{}");
   end Test_Generated_Errors;

   ------------------
   -- Test_Scalars --
   ------------------

   procedure Test_Scalars is
   begin
      Title ("scalars");

      Check ("Int", "-2147483648");
      Check ("Int", "2147483648");
      Check ("Int", "1.0");
      Check ("Int", "1e2");
      Check ("Int", """1""");
      Check ("Int", "true");
      Check ("Int", "null");
      Check ("Int", "{}");
      Check ("Int", "[1]");
      Check ("Long", "9223372036854775807");
      Check ("Long", "9223372036854775808");
      Check ("Integer", "-123456789012345678901234567890");
      Check ("Short", "-32768");
      Check ("Short", "32768");
      Check ("Byte", "127");
      Check ("Byte", "128");
      Check ("Unsigned_Long", "18446744073709551615");
      Check ("Unsigned_Long", "18446744073709551616");
      Check ("Unsigned_Int", "4294967295");
      Check ("Unsigned_Int", "-1");
      Check ("Unsigned_Short", "65535");
      Check ("Unsigned_Byte", "255");
      Check ("Unsigned_Byte", "256");
      Check ("Double", "1");
      Check ("Double", "-2.5E-3");
      Check ("Double", "1e400");
      Check ("Double", "-1e400");
      Check ("Float", "0.25");
      Check ("Float", "1e39");
      Check ("Float", """NaN""");
      Check ("Decimal", "12345678901.125");
      Check ("Boolean", "true");
      Check ("Boolean", "false");
      Check ("Boolean", "1");
      Check ("Boolean", """true""");
      Check ("Enum", """Red""");
      Check ("Enum", "0");
      Check ("Base64", """QVdT""");
      Check ("Derived", "5");
      Check ("Unknown_Type", "5");
      Check ("Any", "1");
      Check ("Any", "2147483648");
      Check ("Any", "9223372036854775808");
      Check ("Any", "1.5");
      Check ("Any", "true");
      Check ("Any", """str""");
      Check ("Not_There", "1");
   end Test_Scalars;

   ------------------
   -- Test_Strings --
   ------------------

   procedure Test_Strings is
      BS        : constant Character := '\';
      Truncated : constant String :=
                    Character'Val (16#C3#) & Character'Val (16#A9#)
                    & Character'Val (16#C3#);
      --  A UTF-8 string whose last character is not complete
   begin
      Title ("strings");

      Check ("String", """""");
      Check ("String", """a""");
      Check ("String", """" & BS & """" & BS & BS & BS & "/""");
      Check ("String", """" & BS & "b" & BS & "f" & BS & "n" & BS & "r"
             & BS & "t""");
      Check ("String", """" & BS & "u0001" & BS & "u001F" & BS & "u007f""");

      --  e acute, escaped and in UTF-8

      Check ("String", """" & BS & "u00e9""");
      Check
        ("String", '"' & Character'Val (16#C3#) & Character'Val (16#A9#)
         & '"');
      Put_Line
        ("Ada string "
         & Printable (Types.Get (Load ("String", """" & BS & "u00e9"""))));

      --  Not supported by the SOAP strings: euro sign, a surrogate pair and a
      --  lone surrogate.

      Check ("String", """" & BS & "u20ac""");
      Check ("String", """" & BS & "ud83d" & BS & "ude00""");
      Check ("String", """" & BS & "ud83d""");

      --  Not valid: Latin-1 character, control character, unknown escape
      --  sequence and string not closed.

      Check ("String", '"' & Character'Val (16#E9#) & '"');
      Check ("String", '"' & Truncated & '"');
      Check ("String", '"' & ASCII.LF & '"');
      Check ("String", """" & BS & "x""");
      Check ("String", """abc");

      Check ("Normalized", """a b""");
      Check ("Token", """a b""");
      Check ("URI", """http://localhost/a?b=c&d""");
   end Test_Strings;

   --------------------
   -- Test_Structure --
   --------------------

   procedure Test_Structure is
   begin
      Title ("parameters");

      Check_Call ("empty", "{}");
      Check_Call ("two", " { ""Int"" : 1 , ""String"" : ""a"" } ");
      Check_Call ("null", "{""Int"":null}");
      Check_Call ("unknown", "{""X"":[[{""Int"":2}],null],""Int"":1}");
      Check_Call ("duplicate", "{""Int"":1,""Int"":2}");
      Check_Call ("duplicate null", "{""Int"":1,""Int"":null}");
      Check_Call ("escaped name", "{""" & '\' & "u0049nt"":3}");
      Check_Call ("array", "[1]");
      Check_Call ("value", "1");
      Check_Call ("no text", "");
      Check_Call ("not closed", "{""Int"":1");
      Check_Call ("trailing comma", "{""Int"":1,}");
      Check_Call ("trailing data", "{""Int"":1} {}");
      Check_Call ("not closed in unknown", "{""X"":[{}");
      Check_Call ("leading zero", "{""Int"":01}");
   end Test_Structure;

   ----------------
   -- Test_Times --
   ----------------

   procedure Test_Times is
      T  : constant Calendar.Time :=
             Calendar.Formatting.Time_Of (2026, 7, 14, 10, 20, 30);
      --  UTC time
      D  : constant Types.XSD_Duration := Types.D (3723.5, "Duration");
      use type Types.Local_Time;
   begin
      Title ("times");

      Put_Line
        ("UTC "
         & Boolean'(Types.Get (Load ("Date_Time", """2026-07-14T10:20:30Z"""))
                    = T)'Image);
      Put_Line
        ("offset "
         & Boolean'(Types.Get
                      (Load ("Date_Time", """2026-07-14T12:20:30+02:00"""))
                    = T)'Image);
      Put_Line
        ("dateTime "
         & Boolean'(Types.Get
                      (Load
                         ("Date_Time",
                          JSON.Image (Types.T (T, "Date_Time")))) = T)'Image);

      declare
         O : constant Types.Object'Class := Load ("Date", """2026-07-14""");
         V : constant Types.Local_Date := Types.Get (O);
      begin
         Put_Line
           ("date "
            & Boolean'
                (Calendar.Time (V)
                 = Calendar.Formatting.Time_Of (2026, 7, 14))'Image
            & ' '
            & Boolean'
                (String'(JSON.Image (O))
                 = '"' & Types.Image (O) & '"')'Image);
      end;

      declare
         O : constant Types.Object'Class := Load ("Time", """10:20:30""");
         V : constant Types.Local_Time := Types.Get (O);
      begin
         Put_Line
           ("time "
            & Boolean'(Types.Get (Load ("Time", JSON.Image (O))) = V)'Image);
      end;

      Check ("Duration", JSON.Image (D));
      Check ("Duration", """1 hour""");
      Check ("Date_Time", """yesterday""");
      Check ("Date_Time", """2026-13-14T10:20:30Z""");
      Check ("Date_Time", "1");
   end Test_Times;

   ------------------
   -- Test_Untyped --
   ------------------

   procedure Test_Untyped is
      use Ada.Strings.Fixed;

      Empty : WSDL.Schema.Definition renames WSDL.Schema.Empty;

      P : constant Message.Payload.Object :=
            JSON.Load_Payload
              ("{""I"":12,""F"":1.5,""S"":""a"",""B"":true,""N"":null,"
               & """R"":{""X"":1},""A"":[1,2]}", "P");
      L : constant SOAP.Parameters.List := Message.Parameters (P);
   begin
      Title ("no schema");

      Put_Line ("I" & Integer'(SOAP.Parameters.Get (L, "I"))'Image);
      Put_Line
        ("F "
         & Boolean'(Long_Float'(SOAP.Parameters.Get (L, "F")) = 1.5)'Image);
      Put_Line ("S " & String'(SOAP.Parameters.Get (L, "S")));
      Put_Line ("B " & Boolean'(SOAP.Parameters.Get (L, "B"))'Image);
      Put_Line ("N " & SOAP.Parameters.Exist (L, "N")'Image);
      Put_Line
        ("X" & Integer'(Types.Get
                          (Types.V
                             (Types.SOAP_Record'(SOAP.Parameters.Get (L, "R")),
                              "X")))'Image);
      Put_Line
        ("A" & Types.Size
                 (Types.SOAP_Array'(SOAP.Parameters.Get (L, "A")))'Image);

      Check_Call
        ("nested 90", "{""A"":" & 90 * "[" & 90 * "]" & '}', Empty);
      Check_Call
        ("nested 200", "{""A"":" & 200 * "[" & 200 * "]" & '}', Empty);
      Check_Call
        ("nested 100_000", "{""A"":" & 100_000 * "[" & '}', Empty);
      Check_Call
        ("nested 100_000 unknown",
         "{""X"":" & 100_000 * "[" & 100_000 * "]" & '}');
   end Test_Untyped;

   --------------
   -- Test_XML --
   --------------

   procedure Test_XML is
      O : Orders.Types.Order_Type;
   begin
      Title ("from XML");

      O := Get_Order
        (JSON.Load_Payload
           ("{""Item"":{""Codes"":[1],""Lines"":[{""Product"":""p"","
            & """Quantity"":2}],""Load"":{""unit"":""g"","
            & """attribute_value"":1},""Paid"":{""Card"":""x""},"
            & """Serial"":3,""Status"":""Pending"",""Notes"":[""a"",""b""],"
            & """Customer"":""c"",""Id"":1}}",
            "Store", Orders.Schema));

      declare
         XML : constant Unbounded_String :=
                 Message.XML.Image (To_Payload (O), Orders.Schema);
         P   : constant Message.Payload.Object :=
                 Message.XML.Load_Payload (XML, Schema => Orders.Schema);
      begin
         --  The repeated elements are separate objects when read from XML

         Put_Line (JSON.Image (P));
         Put_Line
           ("same record "
            & Boolean'
                (Get_Order
                   (JSON.Load_Payload
                      (JSON.Image (P), "Store", Orders.Schema)) = O)'Image);
      end;
   end Test_XML;

begin
   Schema.Insert ("Color", "@enum");
   Schema.Insert ("Small", "xsd:short");

   Add ("Any", "xsd:anyType");
   Add ("Base64", "xsd:base64Binary");
   Add ("Boolean", "xsd:boolean");
   Add ("Byte", "xsd:byte");
   Add ("Date", "xsd:date");
   Add ("Date_Time", "xsd:dateTime");
   Add ("Decimal", "xsd:decimal");
   Add ("Derived", "Small");
   Add ("Double", "xsd:double");
   Add ("Duration", "xsd:duration");
   Add ("Enum", "Color");
   Add ("Float", "xsd:float");
   Add ("Int", "xsd:int");
   Add ("Integer", "xsd:integer");
   Add ("Long", "xsd:long");
   Add ("Normalized", "xsd:normalizedString");
   Add ("Short", "xsd:short");
   Add ("String", "xsd:string");
   Add ("Time", "xsd:time");
   Add ("Token", "xsd:token");
   Add ("URI", "xsd:anyURI");
   Add ("Unknown_Type", "tns:Nothing");
   Add ("Unsigned_Byte", "xsd:unsignedByte");
   Add ("Unsigned_Int", "xsd:unsignedInt");
   Add ("Unsigned_Long", "xsd:unsignedLong");
   Add ("Unsigned_Short", "xsd:unsignedShort");

   Test_Scalars;
   Test_Floats;
   Test_Strings;
   Test_Times;
   Test_Structure;
   Test_Untyped;
   Test_Generated;
   Test_Generated_Errors;
   Test_XML;
end SOAP_JSON;
