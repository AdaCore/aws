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

with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Exceptions;
with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with GNATCOLL.Buffer;
with GNATCOLL.JSON;

with AWS.Containers.Key_Value;

with SOAP.Name_Space;
with SOAP.Parameters;
with SOAP.Types.Set;
with SOAP.Types.Untyped;
with SOAP.Utils;

package body SOAP.Message.JSON is

   use Ada;

   package Key_Value renames AWS.Containers.Key_Value;

   Max_Untyped_Depth : constant := 100;
   --  Maximum nesting level accepted for data not described by the schema. The
   --  nesting level is otherwise limited by the schema itself.

   type Decoder is limited record
      Reader : GNATCOLL.Buffer.Reader;
      Parser : GNATCOLL.JSON.JSON_Parser;
      Schema : WSDL.Schema.Definition;
   end record;

   subtype Event is GNATCOLL.JSON.JSON_Parser_Event;

   use all type GNATCOLL.JSON.JSON_Parser_Event_Kind;

   --  Encoding

   procedure Append_Fields
     (Set    : Types.Set.Object;
      Result : in out Unbounded_String);
   --  Append the JSON object whose fields are the objects in Set. Objects with
   --  the same name (repeated XML elements) are grouped into an array.

   procedure Append_String
     (Str    : String;
      Result : in out Unbounded_String);
   --  Append the JSON string for Str which is UTF-8 encoded

   procedure Append_Value
     (O      : Types.Object'Class;
      Result : in out Unbounded_String);
   --  Append the JSON value for O

   generic
      type T is digits <>;
      Digits_Count : Positive;
   function Float_Image_G (Value : T; Image : String) return String;
   --  Returns the JSON number for Value. Image is the standard image, which is
   --  used if it is exact. Digits_Count is the number of digits needed after
   --  the point to have an exact representation of any value.

   --  Decoding

   procedure Error (Path, Message : String) with No_Return;
   --  Raises Data_Error for the object Path

   function Full_Name (Scope, Name : String) return String is
     (if Scope = "" then Name else Scope & '.' & Name);

   function Next (D : in out Decoder) return Event;
   --  Returns next JSON event

   function To_String (D : Decoder; E : Event) return String;
   --  Returns the value for a string event, using the encoding of the SOAP
   --  strings.

   function Is_Described
     (Schema : WSDL.Schema.Definition;
      Scope  : String) return Boolean;
   --  Returns True if Scope is described by Schema

   function Item_Name
     (Schema : WSDL.Schema.Definition;
      Path   : String) return String;
   --  Returns the name of the first element described into Path or the empty
   --  string if there is none. For an array, this is the name of the items.

   function Root_Type
     (Schema : WSDL.Schema.Definition;
      T_Name : String) return String;
   --  Returns the standard type name without name-space for T_Name or "@enum".
   --  Returns the empty string if T_Name is not a simple type.

   procedure Skip (D : in out Decoder; E : Event);
   --  Skip the value starting with E

   function Load_Fields
     (D       : in out Decoder;
      Scope   : String;
      Typed   : Boolean;
      Depth   : Natural) return Types.Set.Object;
   --  Returns the fields of an object, the start event has been read. Typed is
   --  True if Scope is described by the schema.

   function Load_Typed
     (D    : in out Decoder;
      E    : Event;
      Name : String;
      Path : String) return Types.Object'Class;
   --  Returns the object Name whose value is starting with E. The type is the
   --  one described into the schema for Path.

   function Load_Scalar
     (D      : Decoder;
      E      : Event;
      Name   : String;
      Path   : String;
      T_Name : String;
      Root   : String) return Types.Object'Class;
   --  Returns the object Name for a simple type. T_Name is the type name as
   --  found in the schema and Root the corresponding standard type.

   function Load_Any
     (D    : in out Decoder;
      E    : Event;
      Name : String;
      Path : String) return Types.Object'Class;
   --  Returns the object Name for an xsd:anyType. The type is deduced from the
   --  JSON value.

   function Load_Untyped
     (D     : in out Decoder;
      E     : Event;
      Name  : String;
      Path  : String;
      Depth : Natural) return Types.Object'Class;
   --  Returns the object Name when the type is not known

   function Load_Parameters
     (JSON   : String;
      Scope  : String;
      Schema : WSDL.Schema.Definition) return SOAP.Parameters.List;
   --  Returns the parameters for the given JSON object

   function Get_Scope
     (Schema : WSDL.Schema.Definition;
      Name   : String) return String;
   --  Returns the scope to use for the message Name, this depends on the
   --  binding style.

   generic
      type Result_Type (<>) is private;
      with function Decode (D : in out Decoder) return Result_Type;
   function Load_Document_G
     (JSON   : String;
      Schema : WSDL.Schema.Definition) return Result_Type;
   --  Decode a full JSON document, check that there is nothing after the value
   --  and convert errors of the JSON parser to Data_Error.

   -------------------
   -- Append_Fields --
   -------------------

   procedure Append_Fields
     (Set    : Types.Set.Object;
      Result : in out Unbounded_String)
   is
      type Field is record
         Name  : Unbounded_String;
         Value : Unbounded_String;
         Count : Positive;
      end record;

      package Field_Vectors is new Containers.Vectors (Positive, Field);

      package Name_Maps is
        new Containers.Indefinite_Ordered_Maps (String, Positive);

      Fields : Field_Vectors.Vector;
      Names  : Name_Maps.Map;
   begin
      --  Get the fields with the corresponding value(s)

      for O of Set loop
         if O not in Types.XSD_Null'Class then
            declare
               Name     : constant String := Types.Name (O);
               Position : constant Name_Maps.Cursor := Names.Find (Name);
               Value    : Unbounded_String;
            begin
               Append_Value (O, Value);

               if Name_Maps.Has_Element (Position) then
                  declare
                     F : Field renames Fields (Names (Position));
                  begin
                     F.Count := @ + 1;
                     Append (F.Value, "," & Value);
                  end;

               else
                  Fields.Append
                    (Field'(To_Unbounded_String (Name), Value, 1));
                  Names.Insert (Name, Fields.Last_Index);
               end if;
            end;
         end if;
      end loop;

      --  And output them

      Append (Result, '{');

      for K in Fields.First_Index .. Fields.Last_Index loop
         if K > Fields.First_Index then
            Append (Result, ',');
         end if;

         Append_String
           (Utils.To_Utf8 (To_String (Fields (K).Name)), Result);
         Append (Result, ':');

         if Fields (K).Count = 1 then
            Append (Result, Fields (K).Value);
         else
            Append (Result, '[' & Fields (K).Value & ']');
         end if;
      end loop;

      Append (Result, '}');
   end Append_Fields;

   -------------------
   -- Append_String --
   -------------------

   procedure Append_String
     (Str    : String;
      Result : in out Unbounded_String)
   is
      Hex   : constant array (0 .. 15) of Character := "0123456789abcdef";
      First : Positive := Str'First;
      --  First character not yet appended to the result
   begin
      Append (Result, '"');

      --  The characters to be escaped are listed in RFC 8259, 7

      for K in Str'Range loop
         if Str (K) in '"' | '\' | ASCII.NUL .. ASCII.US then
            Append (Result, Str (First .. K - 1));
            First := K + 1;

            case Str (K) is
               when '"' | '\' =>
                  Append (Result, '\' & Str (K));
               when ASCII.BS  =>
                  Append (Result, "\b");
               when ASCII.FF  =>
                  Append (Result, "\f");
               when ASCII.LF  =>
                  Append (Result, "\n");
               when ASCII.CR  =>
                  Append (Result, "\r");
               when ASCII.HT  =>
                  Append (Result, "\t");
               when others    =>
                  Append
                    (Result,
                     "\u00"
                     & Hex (Character'Pos (Str (K)) / 16)
                     & Hex (Character'Pos (Str (K)) mod 16));
            end case;
         end if;
      end loop;

      Append (Result, Str (First .. Str'Last));
      Append (Result, '"');
   end Append_String;

   ------------------
   -- Append_Value --
   ------------------

   procedure Append_Value
     (O      : Types.Object'Class;
      Result : in out Unbounded_String)
   is
      pragma Suppress (Validity_Check);
      --  Needed to handle the special floating point values

      function Image is new Float_Image_G (Float, 8);
      function Image is new Float_Image_G (Long_Float, 16);

   begin
      if O in Types.XSD_Any_Type'Class then
         Append_Value (Types.V (Types.XSD_Any_Type (O)).all, Result);

      elsif O in Types.XSD_Null'Class then
         Append (Result, "null");

      elsif O in Types.SOAP_Record'Class then
         --  This is also for SOAP_Attribute
         Append_Fields (Types.V (Types.Composite'Class (O)), Result);

      elsif O in Types.SOAP_Array'Class then
         --  This is also for SOAP_Set

         declare
            First : Boolean := True;
         begin
            Append (Result, '[');

            for E of Types.V (Types.Composite'Class (O)) loop
               if not First then
                  Append (Result, ',');
               end if;

               Append_Value (E, Result);
               First := False;
            end loop;

            Append (Result, ']');
         end;

      elsif O in Types.XSD_Boolean'Class then
         Append
           (Result,
            (if Types.V (Types.XSD_Boolean (O)) then "true" else "false"));

      elsif O in Types.XSD_Float'Class then
         Append
           (Result,
            Image (Types.V (Types.XSD_Float (O)), Types.Image (O)));

      elsif O in Types.XSD_Double'Class then
         Append
           (Result,
            Image (Types.V (Types.XSD_Double (O)), Types.Image (O)));

      elsif O in Types.XSD_Long'Class
               | Types.XSD_Integer'Class
               | Types.XSD_Int'Class
               | Types.XSD_Short'Class
               | Types.XSD_Byte'Class
               | Types.XSD_Decimal'Class
               | Types.XSD_Unsigned_Long'Class
               | Types.XSD_Unsigned_Int'Class
               | Types.XSD_Unsigned_Short'Class
               | Types.XSD_Unsigned_Byte'Class
      then
         Append (Result, Types.Image (O));

      elsif O in Types.SOAP_Enumeration'Class then
         --  An enumeration is not recorded as UTF-8
         Append_String (Utils.To_Utf8 (Types.Image (O)), Result);

      else
         Append_String (Types.Image (O), Result);
      end if;
   end Append_Value;

   -----------
   -- Error --
   -----------

   procedure Error (Path, Message : String) is
   begin
      raise Data_Error with Path & ": " & Message;
   end Error;

   -------------------
   -- Float_Image_G --
   -------------------

   function Float_Image_G (Value : T; Image : String) return String is
      pragma Suppress (Validity_Check);

      package T_IO is new Text_IO.Float_IO (T);

      Buffer : String (1 .. Digits_Count + 20);
   begin
      if Image in "NaN" | "+INF" | "-INF" then
         --  RFC 8259, 6: Infinity and NaN are not permitted
         raise Data_Error with Image & " has no JSON representation";

      elsif T'Value (Image) = Value then
         return Strings.Fixed.Trim (Image, Strings.Both);

      else
         T_IO.Put (Buffer, Value, Aft => Digits_Count, Exp => 4);
         return Strings.Fixed.Trim (Buffer, Strings.Both);
      end if;
   end Float_Image_G;

   ---------------
   -- Get_Scope --
   ---------------

   function Get_Scope
     (Schema : WSDL.Schema.Definition;
      Name   : String) return String
   is
      use type WSDL.Schema.Binding_Style;
   begin
      if WSDL.Schema.Get_Binding_Style (Schema) = WSDL.Schema.Document then
         return "";
      else
         return Name;
      end if;
   end Get_Scope;

   -----------
   -- Image --
   -----------

   function Image (O : Types.Object'Class) return Unbounded_String is
   begin
      return Result : Unbounded_String do
         Append_Value (O, Result);
      end return;
   end Image;

   function Image (O : Types.Object'Class) return String is
   begin
      return To_String (Unbounded_String'(Image (O)));
   end Image;

   function Image (M : Message.Object'Class) return Unbounded_String is
   begin
      return Result : Unbounded_String do
         Append_Fields (SOAP.Parameters.Get (Parameters (M)), Result);
      end return;
   end Image;

   function Image (M : Message.Object'Class) return String is
   begin
      return To_String (Unbounded_String'(Image (M)));
   end Image;

   ------------------
   -- Is_Described --
   ------------------

   function Is_Described
     (Schema : WSDL.Schema.Definition;
      Scope  : String) return Boolean is
   begin
      if Scope = "" then
         return Schema.Contains ("@binding.style");
      else
         return Item_Name (Schema, Scope) /= "";
      end if;
   end Is_Described;

   ---------------
   -- Item_Name --
   ---------------

   function Item_Name
     (Schema : WSDL.Schema.Definition;
      Path   : String) return String
   is
      Prefix   : constant String := Path & '.';
      Position : constant Key_Value.Cursor := Schema.Ceiling (Prefix);
   begin
      --  The keys are ordered, so all elements of Path are following Prefix

      if Key_Value.Has_Element (Position) then
         declare
            Key   : constant String := Key_Value.Key (Position);
            First : constant Positive := Key'First + Prefix'Length;
            Last  : Natural := First - 1;
         begin
            if Strings.Fixed.Head (Key, Prefix'Length) = Prefix then
               while Last < Key'Last
                 and then Key (Last + 1) not in '.' | '@'
               loop
                  Last := @ + 1;
               end loop;

               return Key (First .. Last);
            end if;
         end;
      end if;

      return "";
   end Item_Name;

   ----------
   -- Load --
   ----------

   function Load
     (JSON   : String;
      Name   : String;
      Scope  : String;
      Schema : WSDL.Schema.Definition := WSDL.Schema.Empty)
      return Types.Object'Class
   is
      function Decode (D : in out Decoder) return Types.Object'Class;
      --  Decode the value

      ------------
      -- Decode --
      ------------

      function Decode (D : in out Decoder) return Types.Object'Class is
         Path : constant String := Full_Name (Scope, Name);
         E    : constant Event := Next (D);
      begin
         if not Is_Described (D.Schema, Scope) then
            return Load_Untyped (D, E, Name, Path, Depth => 1);

         elsif D.Schema.Contains (Path & "@is_a") then
            return Load_Typed (D, E, Name, Path);

         else
            Error (Path, "not found in the schema");
         end if;
      end Decode;

      function Decode
        (D : in out Decoder) return Types.Object_Safe_Pointer
      is (Types."+" (Types.Object'Class'(Decode (D))));

      function Load_Object is
        new Load_Document_G (Types.Object_Safe_Pointer, Decode);

   begin
      return Types."-" (Load_Object (JSON, Schema));
   end Load;

   --------------
   -- Load_Any --
   --------------

   function Load_Any
     (D    : in out Decoder;
      E    : Event;
      Name : String;
      Path : String) return Types.Object'Class
   is
      use type Types.Big_Integer;
   begin
      case E.Kind is
         when INTEGER_VALUE =>
            declare
               V : constant Types.Big_Integer :=
                     Types.Big_Integer
                       (Numerics.Big_Numbers.Big_Integers.From_String
                          (D.Reader.Token (E.First, E.Last)));
               S : constant String := D.Reader.Token (E.First, E.Last);
            begin
               --  Use the smallest type starting with the most common one

               if V >= Types.Big_Integer'(-2 ** 31)
                 and then V < Types.Big_Integer'(2 ** 31)
               then
                  return Types.I (Integer'Value (S), Name);

               elsif V >= Types.Big_Integer'(-2 ** 63)
                 and then V < Types.Big_Integer'(2 ** 63)
               then
                  return Types.L (Types.Long'Value (S), Name);

               else
                  return Types.BI (V, Name);
               end if;
            end;

         when NUMBER_VALUE =>
            return Load_Scalar
              (D, E, Name, Path, Types.XML_Double, "double");

         when STRING_VALUE =>
            return Load_Scalar
              (D, E, Name, Path, Types.XML_String, "string");

         when others =>
            return Load_Untyped (D, E, Name, Path, Depth => 1);
      end case;
   end Load_Any;

   ---------------------
   -- Load_Document_G --
   ---------------------

   function Load_Document_G
     (JSON   : String;
      Schema : WSDL.Schema.Definition) return Result_Type
   is
      D : Decoder :=
            (Reader => GNATCOLL.Buffer.Open_String (JSON),
             Parser => <>,
             Schema => Schema);
   begin
      return Result : constant Result_Type := Decode (D) do
         if Next (D).Kind /= DOC_END then
            raise Data_Error with "invalid JSON";
         end if;
      end return;
   exception
      when E : GNATCOLL.JSON.Invalid_JSON_Stream =>
         raise Data_Error
           with "invalid JSON, " & Exceptions.Exception_Message (E);
   end Load_Document_G;

   -----------------
   -- Load_Fields --
   -----------------

   function Load_Fields
     (D       : in out Decoder;
      Scope   : String;
      Typed   : Boolean;
      Depth   : Natural) return Types.Set.Object
   is
      package Name_Sets is new Containers.Indefinite_Ordered_Sets (String);

      Names  : Name_Sets.Set;
      Result : Types.Set.Object;
   begin
      loop
         declare
            N : constant Event := Next (D);
         begin
            exit when N.Kind = OBJECT_END;

            declare
               Name : constant String := To_String (D, N);
               Path : constant String := Full_Name (Scope, Name);
               E    : constant Event := Next (D);
            begin
               if Typed and then not D.Schema.Contains (Path & "@is_a") then
                  Skip (D, E);

               else
                  --  RFC 8259, 4: the names within an object should be unique,
                  --  the behavior is otherwise unpredictable.

                  if Names.Contains (Name) then
                     Error (Path, "duplicate field");
                  end if;

                  Names.Insert (Name);

                  if E.Kind = NULL_VALUE then
                     --  Same as a missing field
                     null;

                  elsif Typed then
                     Result.Append (Load_Typed (D, E, Name, Path));

                  else
                     Result.Append (Load_Untyped (D, E, Name, Path, Depth));
                  end if;
               end if;
            end;
         end;
      end loop;

      return Result;
   end Load_Fields;

   --------------------
   -- Load_Parameter --
   --------------------

   function Load_Parameter
     (Values         : AWS.Parameters.List;
      Name           : String;
      Procedure_Name : String;
      Schema         : WSDL.Schema.Definition)
      return Types.Object'Class
   is
      Scope : constant String := Get_Scope (Schema, Procedure_Name);
      Path  : constant String := Full_Name (Scope, Name);
      Text  : Unbounded_String;

      procedure Append_Text (Value, T_Name, Root : String);
      --  Append the JSON value for the text Value. T_Name is the name of the
      --  type and Root the corresponding standard type.

      -----------------
      -- Append_Text --
      -----------------

      procedure Append_Text (Value, T_Name, Root : String) is
      begin
         if Root = "boolean" then
            if Value not in "true" | "false" then
               Error (Path, "boolean expected for type " & T_Name);
            end if;

            Append (Text, Value);

         elsif Root in "float" | "double" | "decimal" | "integer"
                 | "long" | "int" | "short" | "byte"
                 | "unsignedLong" | "unsignedInt" | "unsignedShort"
                 | "unsignedByte"
         then
            --  Same representation as in JSON, the other values and the spaces
            --  accepted around a JSON number are rejected here.

            if Value = ""
              or else (for some C of Value =>
                         C not in '0' .. '9' | '+' | '-' | '.' | 'e' | 'E')
            then
               Error (Path, "number expected for type " & T_Name);
            end if;

            Append (Text, Value);

         else
            Append_String (Value, Text);
         end if;
      end Append_Text;

   begin
      if not Schema.Contains (Path & "@is_a") then
         Error (Path, "not found in the schema");
      end if;

      declare
         T_Name : constant String := Schema (Path & "@is_a");
      begin
         if T_Name = "@array" then
            --  The type of the items is not described if this is a standard
            --  one, they are then converted from the string.

            declare
               Item   : constant String :=
                          Full_Name (Path, Item_Name (Schema, Path)) & "@is_a";
               I_Name : constant String :=
                          (if Schema.Contains (Item)
                           then Schema (Item)
                           else "xsd:string");
               Root   : constant String := Root_Type (Schema, I_Name);
            begin
               Append (Text, '[');

               for K in 1 .. Values.Count (Name) loop
                  if K > 1 then
                     Append (Text, ',');
                  end if;

                  Append_Text (Values.Get (Name, K), I_Name, Root);
               end loop;

               Append (Text, ']');
            end;

         elsif Values.Count (Name) = 0 then
            Error (Path, "parameter missing");

         elsif Values.Count (Name) > 1 then
            Error (Path, "more than one value");

         else
            Append_Text
              (Values.Get (Name), T_Name, Root_Type (Schema, T_Name));
         end if;

         return Load (To_String (Text), Name, Scope, Schema);
      end;
   end Load_Parameter;

   ---------------------
   -- Load_Parameters --
   ---------------------

   function Load_Parameters
     (JSON   : String;
      Scope  : String;
      Schema : WSDL.Schema.Definition) return SOAP.Parameters.List
   is
      function Decode (D : in out Decoder) return SOAP.Parameters.List;
      --  Decode the object whose fields are the parameters

      ------------
      -- Decode --
      ------------

      function Decode (D : in out Decoder) return SOAP.Parameters.List is
      begin
         if Next (D).Kind /= OBJECT_START then
            raise Data_Error with "a JSON object is expected for parameters";
         end if;

         return SOAP.Parameters.To_List
           (Load_Fields
              (D, Scope,
               Typed => Is_Described (D.Schema, Scope),
               Depth => 1));
      end Decode;

      function Load_List is
        new Load_Document_G (SOAP.Parameters.List, Decode);

   begin
      return Load_List (JSON, Schema);
   end Load_Parameters;

   ------------------
   -- Load_Payload --
   ------------------

   function Load_Payload
     (JSON           : String;
      Procedure_Name : String;
      Schema         : WSDL.Schema.Definition := WSDL.Schema.Empty)
      return Message.Payload.Object is
   begin
      return Message.Payload.Build
        (Procedure_Name,
         Load_Parameters (JSON, Get_Scope (Schema, Procedure_Name), Schema));
   end Load_Payload;

   -------------------
   -- Load_Response --
   -------------------

   function Load_Response
     (JSON           : String;
      Procedure_Name : String;
      Schema         : WSDL.Schema.Definition := WSDL.Schema.Empty)
      return Message.Response.Object
   is
      Name : constant String := Procedure_Name & "Response";
   begin
      return Result : Message.Response.Object do
         Set_Wrapper_Name (Result, Name);
         Set_Name_Space (Result, SOAP.Name_Space.AWS);
         Set_Parameters
           (Result, Load_Parameters (JSON, Get_Scope (Schema, Name), Schema));
      end return;
   end Load_Response;

   -----------------
   -- Load_Scalar --
   -----------------

   function Load_Scalar
     (D      : Decoder;
      E      : Event;
      Name   : String;
      Path   : String;
      T_Name : String;
      Root   : String) return Types.Object'Class
   is
      function Token return String is (D.Reader.Token (E.First, E.Last));
      --  The text of the number

      function Str return String is (To_String (D, E));
      --  The value of the string

      procedure Expect
        (Kind    : GNATCOLL.JSON.JSON_Parser_Event_Kind;
         Message : String);
      --  Raises Data_Error if E is not of the given kind

      ------------
      -- Expect --
      ------------

      procedure Expect
        (Kind    : GNATCOLL.JSON.JSON_Parser_Event_Kind;
         Message : String) is
      begin
         if E.Kind /= Kind
           and then not (Kind = NUMBER_VALUE and then E.Kind = INTEGER_VALUE)
         then
            Error (Path, Message & " expected for type " & T_Name);
         end if;
      end Expect;

   begin
      --  First check the kind of value

      if Root = "boolean" then
         if E.Kind not in TRUE_VALUE | FALSE_VALUE then
            Error (Path, "boolean expected for type " & T_Name);
         end if;

      elsif Root in "float" | "double" | "decimal" then
         Expect (NUMBER_VALUE, "number");

      elsif Root in "long" | "int" | "integer" | "short" | "byte"
                  | "unsignedLong" | "unsignedInt" | "unsignedShort"
                  | "unsignedByte"
      then
         Expect (INTEGER_VALUE, "integer");

      else
         Expect (STRING_VALUE, "string");
      end if;

      --  Then create the corresponding object. Invalid values are reported by
      --  exceptions of different kinds depending on the type.

      begin
         if Root = "@enum" then
            return Types.E (Str, T_Name, Name);

         elsif Root = "string" then
            return Types.XSD_String'(Types.S (Str, Name, T_Name));

         elsif Root = "boolean" then
            return Types.B (E.Kind = TRUE_VALUE, Name, T_Name);

         elsif Root = "int" then
            return Types.I (Integer'Value (Token), Name, T_Name);

         elsif Root = "integer" then
            return Types.BI
              (Types.Big_Integer
                 (Numerics.Big_Numbers.Big_Integers.From_String (Token)),
               Name, T_Name);

         elsif Root = "long" then
            return Types.L (Types.Long'Value (Token), Name, T_Name);

         elsif Root = "short" then
            return Types.S (Types.Short'Value (Token), Name, T_Name);

         elsif Root = "byte" then
            return Types.B (Types.Byte'Value (Token), Name, T_Name);

         elsif Root = "unsignedLong" then
            return Types.UL (Types.Unsigned_Long'Value (Token), Name, T_Name);

         elsif Root = "unsignedInt" then
            return Types.UI (Types.Unsigned_Int'Value (Token), Name, T_Name);

         elsif Root = "unsignedShort" then
            return Types.US (Types.Unsigned_Short'Value (Token), Name, T_Name);

         elsif Root = "unsignedByte" then
            return Types.UB (Types.Unsigned_Byte'Value (Token), Name, T_Name);

         elsif Root = "float" then
            declare
               V : constant Float := Float'Value (Token);
            begin
               --  'Value returns an infinite value on overflow

               if not V'Valid then
                  raise Constraint_Error;
               end if;

               return Types.F (V, Name, T_Name);
            end;

         elsif Root = "double" then
            declare
               V : constant Long_Float := Long_Float'Value (Token);
            begin
               if not V'Valid then
                  raise Constraint_Error;
               end if;

               return Types.D (V, Name, T_Name);
            end;

         elsif Root = "decimal" then
            return Types.D (Types.Decimal'Value (Token), Name, T_Name);

         elsif Root in "dateTime" | "timeInstant" then
            return Utils.Time_Instant (Str, Name, T_Name);

         elsif Root = "date" then
            return Utils.Date (Str, Name, T_Name);

         elsif Root = "time" then
            return Utils.Time (Str, Name, T_Name);

         elsif Root = "duration" then
            return Utils.Duration (Str, Name, T_Name);

         elsif Root in "base64" | "base64Binary" then
            return Types.B64 (Str, Name, T_Name);

         elsif Root = "normalizedString" then
            return Types.XSD_Normalized_String'
              (Types.NS (Str, Name, T_Name));

         elsif Root = "token" then
            return Types.XSD_Token'(Types.T (Str, Name, T_Name));

         elsif Root = "anyURI" then
            return Types.AnyURI (Str, Name, T_Name);
         end if;

      exception
         when Data_Error =>
            raise;
         when others =>
            Error (Path, "invalid value for type " & T_Name);
      end;

      Error (Path, "type " & T_Name & " not supported");
   end Load_Scalar;

   ----------------
   -- Load_Typed --
   ----------------

   function Load_Typed
     (D    : in out Decoder;
      E    : Event;
      Name : String;
      Path : String) return Types.Object'Class
   is
      function Load_Array return Types.SOAP_Array;
      --  Returns the array Path

      function Load_Set return Types.SOAP_Set;
      --  Returns the set Path, the type of the items is the one of Path

      function Load_Single (E : Event) return Types.Object'Class;
      --  Returns a single object

      T_Name : constant String := D.Schema (Path & "@is_a");

      ----------------
      -- Load_Array --
      ----------------

      function Load_Array return Types.SOAP_Array is
         I_Name    : constant String := Item_Name (D.Schema, Path);
         Item      : constant String :=
                       (if I_Name = "" then "item" else I_Name);
         Item_Path : constant String := Full_Name (Path, Item);
         Typed     : constant Boolean :=
                       D.Schema.Contains (Item_Path & "@is_a");
         Items     : Types.Set.Object;
      begin
         loop
            declare
               V : constant Event := Next (D);
            begin
               exit when V.Kind = ARRAY_END;

               if V.Kind = NULL_VALUE then
                  Error (Item_Path, "null value not expected");

               elsif Typed then
                  Items.Append (Load_Typed (D, V, Item, Item_Path));

               else
                  --  The type of the items is not in the schema if this is a
                  --  simple type.
                  Items.Append
                    (Load_Untyped (D, V, Item, Item_Path, Depth => 1));
               end if;
            end;
         end loop;

         return Types.A
           (Items, Name,
            (if D.Schema.Contains (Item_Path)
             then D.Schema (Item_Path)
             else ""));
      end Load_Array;

      --------------
      -- Load_Set --
      --------------

      function Load_Set return Types.SOAP_Set is
         Items : Types.Set.Object;
      begin
         loop
            declare
               V : constant Event := Next (D);
            begin
               exit when V.Kind = ARRAY_END;

               Items.Append (Load_Single (V));
            end;
         end loop;

         return Types.S (Items, Name, T_Name);
      end Load_Set;

      -----------------
      -- Load_Single --
      -----------------

      function Load_Single (E : Event) return Types.Object'Class is
         Root      : constant String := Root_Type (D.Schema, T_Name);
         Is_Record : constant Boolean :=
                       T_Name in "@record" | "@attribute"
                         or else (Root = ""
                                  and then Item_Name (D.Schema, Path) /= "");
      begin
         if E.Kind = NULL_VALUE then
            Error (Path, "null value not expected");

         elsif Is_Record then
            if E.Kind /= OBJECT_START then
               Error (Path, "object expected");

            elsif T_Name = "@attribute" then
               return Types.SOAP_Attribute'
                 (Types.R
                    (Load_Fields (D, Path, Typed => True, Depth => 1), Name));

            else
               return Types.SOAP_Record'
                 (Types.R
                    (Load_Fields (D, Path, Typed => True, Depth => 1), Name));
            end if;

         elsif Root = "anyType" then
            return Load_Any (D, E, Name, Path);

         elsif Root = "" then
            Error (Path, "type " & T_Name & " not found in the schema");

         else
            return Load_Scalar (D, E, Name, Path, T_Name, Root);
         end if;
      end Load_Single;

   begin
      if T_Name = "@array" then
         if E.Kind /= ARRAY_START then
            Error (Path, "array expected");
         end if;

         return Load_Array;

      elsif E.Kind = ARRAY_START and then D.Schema.Contains (Path) then
         --  An optional or repeated element, in this case the schema has also
         --  a definition for the path itself.

         return Load_Set;

      else
         return Load_Single (E);
      end if;
   end Load_Typed;

   ------------------
   -- Load_Untyped --
   ------------------

   function Load_Untyped
     (D     : in out Decoder;
      E     : Event;
      Name  : String;
      Path  : String;
      Depth : Natural) return Types.Object'Class is
   begin
      if Depth > Max_Untyped_Depth then
         raise Data_Error with "too many nested values";
      end if;

      case E.Kind is
         when OBJECT_START =>
            return Types.SOAP_Record'
              (Types.R
                 (Load_Fields (D, Path, Typed => False, Depth => Depth + 1),
                  Name));

         when ARRAY_START =>
            declare
               Items : Types.Set.Object;
            begin
               loop
                  declare
                     V : constant Event := Next (D);
                  begin
                     exit when V.Kind = ARRAY_END;

                     Items.Append
                       (Load_Untyped (D, V, "item", Path, Depth + 1));
                  end;
               end loop;

               return Types.SOAP_Array'(Types.A (Items, Name));
            end;

         when STRING_VALUE =>
            return Types.Untyped.S (To_String (D, E), Name);

         when INTEGER_VALUE | NUMBER_VALUE =>
            return Types.Untyped.S (D.Reader.Token (E.First, E.Last), Name);

         when TRUE_VALUE | FALSE_VALUE =>
            return Types.B (E.Kind = TRUE_VALUE, Name);

         when others =>
            return Types.N (Name, "");
      end case;
   end Load_Untyped;

   ----------
   -- Next --
   ----------

   function Next (D : in out Decoder) return Event is
   begin
      return D.Parser.Parse_Next (D.Reader);
   end Next;

   ---------------------
   -- Parameter_Image --
   ---------------------

   function Parameter_Image (O : Types.Object'Class) return String is
      Result : Unbounded_String;
   begin
      if O in Types.XSD_Any_Type'Class then
         return Parameter_Image (Types.V (Types.XSD_Any_Type (O)).all);

      elsif O in Types.Composite'Class or else O in Types.XSD_Null'Class then
         Error (Types.Name (O), "a simple type is expected");
      end if;

      Append_Value (O, Result);

      --  The text is used as is for the types mapped to a JSON string

      if Element (Result, 1) /= '"' then
         return To_String (Result);

      elsif O in Types.SOAP_Enumeration'Class then
         return Utils.To_Utf8 (Types.Image (O));

      else
         return Types.Image (O);
      end if;
   end Parameter_Image;

   ---------------
   -- Root_Type --
   ---------------

   function Root_Type
     (Schema : WSDL.Schema.Definition;
      T_Name : String) return String
   is
      function Is_Standard (Prefix : String) return Boolean;
      --  Returns True if Prefix is the one of a name-space for standard types

      -----------------
      -- Is_Standard --
      -----------------

      function Is_Standard (Prefix : String) return Boolean is
      begin
         if Schema.Contains (Prefix) then
            return Schema (Prefix) in SOAP.Name_Space.XSD_URL
                                    | SOAP.Name_Space.XSD_URL_Draft_2000
                                    | SOAP.Name_Space.XSD_URL_Draft_1999
                                    | SOAP.Name_Space.SOAPENC_URL;
         else
            return Prefix in "xsd" | "soapenc"
              or else
                (Schema.Contains (SOAP.Name_Space.SOAPENC_URL)
                 and then Schema (SOAP.Name_Space.SOAPENC_URL) = Prefix);
         end if;
      end Is_Standard;

      Result : Unbounded_String := To_Unbounded_String (T_Name);

   begin
      --  Follow the derived types, there is at most one step per definition

      for K in 1 .. Schema.Length loop
         exit when not Schema.Contains (To_String (Result));

         Result := To_Unbounded_String (Schema (To_String (Result)));
      end loop;

      declare
         Name : constant String := To_String (Result);
      begin
         if Name = "@enum" then
            return Name;

         elsif Is_Standard (Utils.NS (Name)) then
            return Utils.No_NS (Name);

         else
            return "";
         end if;
      end;
   end Root_Type;

   ----------
   -- Skip --
   ----------

   procedure Skip (D : in out Decoder; E : Event) is
      Level : Natural := (if E.Kind in OBJECT_START | ARRAY_START
                          then 1 else 0);
   begin
      while Level > 0 loop
         case Next (D).Kind is
            when OBJECT_START | ARRAY_START =>
               Level := @ + 1;
            when OBJECT_END | ARRAY_END =>
               Level := @ - 1;
            when others =>
               null;
         end case;
      end loop;
   end Skip;

   ---------------
   -- To_String --
   ---------------

   function To_String (D : Decoder; E : Event) return String is
   begin
      return Utils.From_Utf8
        (String'(GNATCOLL.JSON.Decode_As_String (E, D.Reader)));
   exception
      when GNATCOLL.JSON.Invalid_JSON_Stream =>
         raise;
      when others =>
         raise Data_Error with "invalid JSON, string not in UTF-8";
   end To_String;

end SOAP.Message.JSON;
