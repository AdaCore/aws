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

with Ada.Characters.Handling;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Exceptions;
with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with GNAT.Regexp;

with AWS.MIME;
with AWS.URL;

with SOAP.Name_Space;
with SOAP.Types;
with SOAP.Utils;
with SOAP.WSDL.Name_Spaces;

with OpenAPI2AWS.JSON;
with WSDL2AWS.WSDL.Parameters;
with WSDL2AWS.WSDL.Types;

package body OpenAPI2AWS.Parser is

   use Ada;
   use Ada.Strings.Unbounded;

   use OpenAPI2AWS.JSON;

   package Parameters renames WSDL2AWS.WSDL.Parameters;
   package Types renames WSDL2AWS.WSDL.Types;

   package Name_Sets is
     new Ada.Containers.Indefinite_Ordered_Sets (String);

   package Name_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps (String, String);

   Max_Depth : constant := 50;
   --  Maximum number of nested references and combined schemas, above this is
   --  a recursive definition.

   procedure Error (N : Node; Message : String) with No_Return;
   --  Raises OpenAPI_Error for the given location

   function "+" (Str : String) return Unbounded_String
     renames To_Unbounded_String;

   function Is_Identifier (Name : String) return Boolean;
   --  Returns True if Name can be used as an Ada identifier

   function To_Identifier (Name : String) return String
     renames WSDL2AWS.Generator.To_Identifier;

   function To_Key (Name : String) return String is
     (Characters.Handling.To_Lower (To_Identifier (Name)));
   --  The key used to compare the Ada names, the casing is not significant

   --------------------------
   -- Simple type analysis --
   --------------------------

   type Simple_Type is record
      XSD         : SOAP.WSDL.Parameter_Type;
      Constraints : Types.Constraints_Def;
      --  The constraints which are not implied by the type
   end record;

   function Is_True (N : Node; Name : String) return Boolean is
     (Node_Access'(Get (N, Name)) /= null
      and then Node_Access'(Get (N, Name)).Mode = K_Boolean
      and then Node_Access'(Get (N, Name)).Is_True);
   --  Returns True if the field Name is true

   function Get_Kind (S : Node) return String;
   --  Returns the type of the schema, the empty string if there is none

   Body_Name : constant String := "x-body-name";
   --  The extension with the name of the parameter when this is the full body,
   --  written by ada2openapi.

   function Get_Simple_Type
     (S : Node; Warn : not null access procedure (Message : String))
      return Simple_Type
     with Pre => S.Mode = K_Object;
   --  Returns the type for a schema which is not an object, an array, an
   --  enumeration or a reference. See OAS 4.4 (Data Types) for the formats.
   --  Warn is called for the values which are not checked.

   function Is_Constrained (C : Types.Constraints_Def) return Boolean is
     (Types."/=" (C, Types.Constraints_Def'(others => <>)));

   procedure Get_Constraints (S : Node; C : out Types.Constraints_Def);
   --  Get the constraints of the schema

   function Has_Unchecked_Keyword (S : Node) return Boolean;
   --  Returns True if the schema has a keyword which restricts the values and
   --  which is not taken into account.

   function Is_Enumeration (S : Node) return Boolean;
   --  Returns True if S can be mapped to an Ada enumeration: the values are
   --  strings, and their Ada names are different.

   function Standard_Type
     (XSD : SOAP.WSDL.Parameter_Type) return Types.Object;
   --  Returns the corresponding standard type

   function To_Regexp (Pattern : String) return String;
   --  Returns the regular expression for GNAT.Regexp equivalent to Pattern, or
   --  the empty string if there is none. A pattern of JSON Schema is a regular
   --  expression of ECMA-262 which can match a part of the value (JSON Schema
   --  Validation, 6.3.3), whereas GNAT.Regexp matches the whole value.

   -----------
   -- Error --
   -----------

   procedure Error (N : Node; Message : String) is
   begin
      raise OpenAPI_Error with To_String (N.Path) & ": " & Message;
   end Error;

   ---------------------
   -- Get_Constraints --
   ---------------------

   procedure Get_Constraints (S : Node; C : out Types.Constraints_Def) is

      function Get_Number (Name : String) return Unbounded_String;

      function Get_Length (Name : String) return Natural;

      function Is_Boolean (S : Node; Name : String) return Boolean is
        (Node_Access'(Get (S, Name)) /= null
         and then Node_Access'(Get (S, Name)).Mode = K_Boolean);

      ----------------
      -- Get_Length --
      ----------------

      function Get_Length (Name : String) return Natural is
         N : constant Node_Access := Get (S, Name, K_Number);
      begin
         return (if N = null
                 then Types.Unset else Natural'Value (Image (N.all)));
      exception
         when Constraint_Error =>
            Error (N.all, "value not supported");
      end Get_Length;

      ----------------
      -- Get_Number --
      ----------------

      function Get_Number (Name : String) return Unbounded_String is
         N : constant Node_Access := Get (S, Name, K_Number);
      begin
         return (if N = null
                 then Null_Unbounded_String else +Image (N.all));
      end Get_Number;

   begin
      C.Min_Inclusive := Get_Number ("minimum");
      C.Max_Inclusive := Get_Number ("maximum");

      --  In the version 3.0 this is a boolean, the bound is minimum or maximum

      if Is_True (S, "exclusiveMinimum") then
         C.Min_Exclusive := C.Min_Inclusive;
         C.Min_Inclusive := Null_Unbounded_String;

      elsif not Is_Boolean (S, "exclusiveMinimum") then
         C.Min_Exclusive := Get_Number ("exclusiveMinimum");
      end if;

      if Is_True (S, "exclusiveMaximum") then
         C.Max_Exclusive := C.Max_Inclusive;
         C.Max_Inclusive := Null_Unbounded_String;

      elsif not Is_Boolean (S, "exclusiveMaximum") then
         C.Max_Exclusive := Get_Number ("exclusiveMaximum");
      end if;

      C.Pattern       := +To_Regexp (Get (S, "pattern"));
      C.Min_Length    := Get_Length ("minLength");
      C.Max_Length    := Get_Length ("maxLength");

      if C.Min_Length = C.Max_Length then
         C.Length     := C.Min_Length;
         C.Min_Length := Types.Unset;
         C.Max_Length := Types.Unset;
      end if;
   end Get_Constraints;

   --------------
   -- Get_Kind --
   --------------

   function Get_Kind (S : Node) return String is
      Kind : constant Node_Access := Get (S, "type");
   begin
      if Kind = null then
         return "";

      elsif Kind.Mode = K_String then
         return Image (Kind.all);

      else
         Error (Kind.all, "more than one type not supported");
      end if;
   end Get_Kind;

   ---------------------
   -- Get_Simple_Type --
   ---------------------

   function Get_Simple_Type
     (S : Node; Warn : not null access procedure (Message : String))
      return Simple_Type
   is

      use all type SOAP.WSDL.Parameter_Type;

      function Get_Integer_Type (Format : String) return Simple_Type;

      Result : Simple_Type;

      ----------------------
      -- Get_Integer_Type --
      ----------------------

      function Get_Integer_Type (Format : String) return Simple_Type is
         use Numerics.Big_Numbers.Big_Integers;

         type Standard_Type is record
            XSD         : SOAP.WSDL.Parameter_Type;
            First, Last : Big_Integer;
         end record;

         function "+" (V : String) return Valid_Big_Integer
           renames From_String;

         All_Types : constant array (1 .. 8) of Standard_Type :=
                       [(P_Byte, -128, 127),
                        (P_Short, -32_768, 32_767),
                        (P_Unsigned_Byte, 0, 255),
                        (P_Unsigned_Short, 0, 65_535),
                        (P_Int, +"-2147483648", +"2147483647"),
                        (P_Unsigned_Int, 0, +"4294967295"),
                        (P_Long,
                         +"-9223372036854775808", +"9223372036854775807"),
                        (P_Unsigned_Long, 0, +"18446744073709551615")];
         --  The smallest types first

         C : Types.Constraints_Def renames Result.Constraints;

      begin
         if Format = "int32" then
            Result.XSD := P_Int;
            return Result;

         elsif Format = "int64" then
            Result.XSD := P_Long;
            return Result;
         end if;

         Result.XSD := P_Integer;

         if C.Min_Inclusive /= Null_Unbounded_String
           and then C.Max_Inclusive /= Null_Unbounded_String
         then
            declare
               First : constant Big_Integer := +To_String (C.Min_Inclusive);
               Last  : constant Big_Integer := +To_String (C.Max_Inclusive);
            begin
               --  Without format, a type is recognized by its range

               for T of All_Types loop
                  if T.First = First and then T.Last = Last then
                     Result.XSD := T.XSD;
                     C.Min_Inclusive := Null_Unbounded_String;
                     C.Max_Inclusive := Null_Unbounded_String;
                     return Result;
                  end if;
               end loop;

               --  Otherwise use the smallest type for this range

               for T of All_Types loop
                  if First >= T.First and then Last <= T.Last then
                     Result.XSD := T.XSD;
                     return Result;
                  end if;
               end loop;
            end;
         end if;

         return Result;

      exception
         when Constraint_Error =>
            Error (S, "integer expected for minimum and maximum");
      end Get_Integer_Type;

      T      : constant String := Get_Kind (S);
      Format : constant String := Get (S, "format");

   begin
      Get_Constraints (S, Result.Constraints);

      if Node_Access'(Get (S, "enum")) /= null then
         Warn ("values of the enumeration not checked");

      elsif Has_Unchecked_Keyword (S) then
         Warn ("a condition on the value is not checked");
      end if;

      if T = "" then
         Error (S, "schema without type not supported");

      elsif T = "integer" then
         return Get_Integer_Type (Format);

      elsif T = "number" then
         Result.XSD := (if Format = "float" then P_Float
                        elsif Format = "double" then P_Double
                        else P_Decimal);

      elsif T = "boolean" then
         Result.XSD := P_Boolean;

      elsif T = "string" then
         Result.XSD :=
           (if Get (S, "contentEncoding") = "base64" then P_B64
            elsif Format = "date-time" then P_Date_Time
            elsif Format = "date" then P_Date
            elsif Format = "time" then P_Time
            elsif Format = "duration" then P_Duration
            elsif Format in "uri" | "uri-reference" then P_Any_URI
            elsif Format = "byte" then P_B64
            else P_String);

      else
         Error (S, "type " & T & " not supported here");
      end if;

      return Result;
   end Get_Simple_Type;

   ---------------------------
   -- Has_Unchecked_Keyword --
   ---------------------------

   function Has_Unchecked_Keyword (S : Node) return Boolean is

      type Keyword is access constant String;

      Unchecked : constant array (Positive range <>) of Keyword :=
                    [new String'("not"),
                     new String'("if"),
                     new String'("const"),
                     new String'("multipleOf"),
                     new String'("prefixItems"),
                     new String'("contains"),
                     new String'("patternProperties"),
                     new String'("propertyNames"),
                     new String'("minProperties"),
                     new String'("maxProperties"),
                     new String'("dependentRequired"),
                     new String'("dependentSchemas"),
                     new String'("unevaluatedItems")];
      --  The keywords of JSON Schema changing the values which are accepted.
      --  The other ones not handled by this tool are annotations.

   begin
      return (for some K of Unchecked =>
                Node_Access'(Get (S, K.all)) /= null)
        or else Is_True (S, "uniqueItems")
        or else (Get (S, "pattern") /= ""
                 and then To_Regexp (Get (S, "pattern")) = "");
   end Has_Unchecked_Keyword;

   --------------------
   -- Is_Enumeration --
   --------------------

   function Is_Enumeration (S : Node) return Boolean is
      Values : constant Node_Access := Get (S, "enum", K_Array);
      Names  : Name_Sets.Set;
   begin
      if Values = null or else Values.Fields.Is_Empty then
         return False;
      end if;

      for V of Values.Fields loop
         --  The null value is handled by Normalize

         if V.Value.Mode /= K_Null then
            if V.Value.Mode /= K_String
              or else Names.Contains (To_Key (Image (V.Value.all)))
              or else (for some C of Image (V.Value.all) =>
                         C in '"' | ASCII.NUL .. ASCII.US | ASCII.DEL
                            | Character'Val (128) .. Character'Last)
            then
               return False;
            end if;

            Names.Insert (To_Key (Image (V.Value.all)));
         end if;
      end loop;

      return not Names.Is_Empty;
   end Is_Enumeration;

   -------------------
   -- Is_Identifier --
   -------------------

   function Is_Identifier (Name : String) return Boolean is
     (Name /= ""
      and then Characters.Handling.Is_Letter (Name (Name'First))
      and then Name (Name'Last) /= '_'
      and then Strings.Fixed.Index (Name, "__") = 0
      and then (for all C of Name =>
                  Characters.Handling.Is_Alphanumeric (C) or else C = '_')
      and then not SOAP.Utils.Is_Ada_Reserved_Word (Name));

   -----------
   -- Parse --
   -----------

   procedure Parse
     (O        : in out WSDL2AWS.Generator.Object;
      Filename : String;
      Service  : String;
      Endpoint : String;
      Ada_Spec : Boolean;
      Skip     : Boolean;
      Quiet    : Boolean)
   is
      use type WSDL2AWS.Generator.Parameter_Location;

      Document : constant not null Node_Access := Load (Filename);

      Service_Name : Unbounded_String;
      Location     : Unbounded_String;
      --  The URL of the server

      Enclosing : Name_Sets.Set;
      --  The names of the schemas being analysed, to detect recursion

      Warnings : Name_Sets.Set;
      --  The warnings already displayed, a schema can be analysed many times

      Name_Spaces : Name_Sets.Set;
      --  The values of the name-spaces

      Media_Type : Unbounded_String;
      --  The type of the last content, see Get_Content

      Operations : Name_Sets.Set;
      --  The keys of the operations already generated

      Type_Names : Name_Maps.Map;
      --  The name of the Ada type for the schema with the given path. The
      --  names Unit.Name, as written by ada2openapi, are using a specific
      --  name-space.

      Type_Keys : Name_Sets.Set;
      --  The keys of the values in Type_Names

      type Schema is record
         S        : Node_Access;
         Nullable : Boolean := False;
      end record;

      function Get_Reference (Ref : String; From : Node) return Node_Access;
      --  Returns the node for the given reference, a JSON pointer into this
      --  document (RFC 6901). From is the node with the reference.

      function Resolve
        (N : not null Node_Access) return not null Node_Access;
      --  Follow the references of an object which is not a schema, see OAS
      --  4.8.23 (Reference Object).

      function Normalize (S : Node; Depth : Natural := 0) return Schema;
      --  Returns an equivalent schema where: there is a single type, null is
      --  described by Nullable, allOf is replaced by the resulting object,
      --  and anyOf and oneOf by the single schema which is not null. A
      --  reference is not followed.

      function Is_Composite (S : Node) return Boolean;
      --  Returns True if the normalized schema S is an object, an array or an
      --  enumeration, the references are followed.

      function Get_Content (N : Node) return Node_Access;
      --  Returns the schema for the JSON content of a request body or of a
      --  response, see OAS 4.8.14 (Media Type Object). Returns null if there
      --  is no content. Media_Type is set to the corresponding type.

      function Get_Type (Name : String) return Types.Object;
      --  Returns the type for a name of Type_Names

      function Get_Type_Name (S : Node; Default : String) return String;
      --  Returns the name of the Ada type for the schema S, set it to Default
      --  or to a similar one if it has no name yet.

      function Is_Character (Name : String; S : Node) return Boolean;
      --  Returns True if S is the schema of the Ada type Character

      function Name_Space_Value (Name : String) return String;
      --  Returns the name-space for the given type name

      function Named_Parameter
        (Name, Type_Name : String;
         S               : Node) return Parameters.Parameter;
      --  Returns the parameter Name whose type is Type_Name described by the
      --  normalized schema S, the type is registered.

      function To_Optional
        (P : Parameters.Parameter) return Parameters.Parameter;
      --  Returns the parameter for an optional P, that is an array with at
      --  most one item. For an array this is the array itself, an empty one is
      --  not sent.

      function To_Parameter
        (Name     : String;
         S        : Node;
         Context  : String;
         Required : Boolean := True;
         Top      : Boolean := False;
         Item     : Boolean := False;
         Output   : Boolean := False) return Parameters.Parameter;
      --  Returns the parameter Name for the schema S. Top is True for a
      --  parameter of an operation, with Output for its result, and Item for
      --  the item of an array. If the schema has no name the one of the type
      --  is Context followed by Name.

      function To_Parameters
        (S       : Node;
         Context : String;
         Top     : Boolean := False) return Parameters.P_Set;
      --  Returns the parameters for all properties of the object S

      procedure Append
        (N        : Node;
         Input    : in out Parameters.P_Set;
         Param    : Parameters.Parameter;
         Location : WSDL2AWS.Generator.Parameter_Location);
      --  Append an input parameter of the operation N

      procedure Check_Name (N : Node; Name : String);
      --  Check that Name can be used for a parameter or a property

      procedure Check_Range
        (Name     : String;
         S        : Node;
         C        : Types.Constraints_Def;
         Required : Boolean;
         Top      : Boolean);
      --  Generate the checks for the constraints of an unnamed type, if this
      --  is not possible write a warning.

      procedure Get_Server;
      --  Set Location, see OAS 4.8.5 (Server Object)

      procedure Get_Service_Name;
      --  Set Service_Name

      procedure Get_Parameters
        (N      : Node;
         Item   : Node;
         Path   : String;
         Proc   : String;
         Result : in out Parameters.P_Set);
      --  Append the parameters which are not in the body, see OAS 4.8.12
      --  (Parameter Object). N is the operation, Item the enclosing path item
      --  whose parameters are shared by all its operations (OAS 4.8.9). Path
      --  is the template of the path and Proc the name of the operation.

      function Get_Path (Path : Node; Name : String) return String;
      --  Returns the full path to be used for the route

      procedure Parse_Operation
        (Method, Template, Path : String; Item, N : Node);
      --  Parse an operation, see OAS 4.8.10 (Operation Object). Item is the
      --  enclosing path item, Template its name and Path the full path.

      procedure Register_Name_Spaces;
      --  Register the name-spaces used by the types

      procedure Warning (N : Node; Message : String);
      --  Display the message for the given location, once

      ------------
      -- Append --
      ------------

      procedure Append
        (N        : Node;
         Input    : in out Parameters.P_Set;
         Param    : Parameters.Parameter;
         Location : WSDL2AWS.Generator.Parameter_Location)
      is
         use type Parameters.P_Set;

         P    : Parameters.P_Set := Input;
         Copy : Parameters.Parameter := Param;
         Key  : constant String := To_Key (To_String (Param.Name));
      begin
         if Key in "connection" | "endpoint" | "timeouts" | "params" then
            Error
              (N, "the name " & To_String (Param.Name) & " is used by the"
               & " generated code");
         end if;

         while P /= null loop
            if To_Key (To_String (P.Name)) = Key then
               Error
                 (N, "more than one parameter named "
                  & To_String (Param.Name));
            end if;

            P := P.Next;
         end loop;

         Copy.Next := null;
         Parameters.Append (Input, Copy);
         O.Add_Location (Location);
      end Append;

      ----------------
      -- Check_Name --
      ----------------

      procedure Check_Name (N : Node; Name : String) is
      begin
         --  The dot is the separator of the names in the generated schema

         if Name = ""
           or else (for some C of Name =>
                      C in '.' | '"' | ASCII.NUL .. ' ' | ASCII.DEL
                         | Character'Val (128) .. Character'Last)
         then
            Error (N, "name """ & Name & """ not supported");
         end if;
      end Check_Name;

      -----------------
      -- Check_Range --
      -----------------

      procedure Check_Range
        (Name     : String;
         S        : Node;
         C        : Types.Constraints_Def;
         Required : Boolean;
         Top      : Boolean)
      is
         Id : constant String := To_Identifier (Name);

         procedure Check (Bound : Unbounded_String; Operator, Text : String);
         --  Generate the check for the given bound, if set

         -----------
         -- Check --
         -----------

         procedure Check
           (Bound : Unbounded_String; Operator, Text : String) is
         begin
            if Bound /= Null_Unbounded_String then
               O.Add_Check
                 (Condition =>
                    (if Required
                     then Id & ' ' & Operator & ' ' & To_String (Bound)
                     else "(for some V of " & Id & " => V " & Operator & ' '
                          & To_String (Bound) & ')'),
                  Message   => Name & ": must be " & Text & ' '
                               & To_String (Bound));
            end if;
         end Check;

         Is_Integer : constant Boolean := Get_Kind (S) = "integer";

      begin
         if Top and then Is_Integer then
            Check (C.Min_Inclusive, "<", "at least");
            Check (C.Max_Inclusive, ">", "at most");
            Check (C.Min_Exclusive, "<=", "greater than");
            Check (C.Max_Exclusive, ">=", "less than");
         end if;

         if not Ada_Spec
           and then not (Top and then Is_Integer)
           and then Is_Constrained (C)
         then
            Warning
              (S, "constraints not checked by the generated code, use a named"
               & " schema");
         end if;
      end Check_Range;

      -----------------
      -- Get_Content --
      -----------------

      function Get_Content (N : Node) return Node_Access is
         Content : constant Node_Access := Get (N, "content", K_Object);
         Result  : Node_Access;
      begin
         Media_Type := +AWS.MIME.Application_JSON;

         if Content = null or else Content.Fields.Is_Empty then
            return null;
         end if;

         for C of Content.Fields loop
            declare
               Name : constant String :=
                        Characters.Handling.To_Lower (To_String (C.Name));
               Stop : constant Natural := Strings.Fixed.Index (Name, ";");
               Kind : constant String :=
                        Strings.Fixed.Trim
                          ((if Stop = 0
                            then Name
                            else Name (Name'First .. Stop - 1)),
                           Strings.Both);
            begin
               --  A range can also be used, the most specific one applies

               if Kind = AWS.MIME.Application_JSON then
                  Result     := C.Value;
                  Media_Type := +Kind;
                  exit;

               elsif Kind in "application/*" | "*/*" then
                  Result     := C.Value;
                  Media_Type := +AWS.MIME.Application_JSON;

               elsif Result = null
                 and then Strings.Fixed.Tail (Kind, 5) = "+json"
               then
                  --  A type based on JSON, RFC 6839, 3.1
                  Result     := C.Value;
                  Media_Type := +Kind;
               end if;
            end;
         end loop;

         if Result = null then
            Error (Content.all, AWS.MIME.Application_JSON & " expected");
         end if;

         Result := Get (Result.all, "schema");

         if Result = null then
            Error (Content.all, "schema expected");
         end if;

         return Result;
      end Get_Content;

      --------------------
      -- Get_Parameters --
      --------------------

      procedure Get_Parameters
        (N      : Node;
         Item   : Node;
         Path   : String;
         Proc   : String;
         Result : in out Parameters.P_Set)
      is
         Shared : constant Node_Access := Get (Item, "parameters", K_Array);
         Own    : constant Node_Access := Get (N, "parameters", K_Array);
         Count  : Natural := 0;
         --  Number of parameters in the path

         procedure Add (P : Node);
         --  Add a parameter

         function Is_Same (Left, Right : Node) return Boolean is
           (String'(Get (Left, "name")) = Get (Right, "name")
            and then String'(Get (Left, "in")) = Get (Right, "in"));
         --  A parameter is identified by its name and its location

         ---------
         -- Add --
         ---------

         procedure Add (P : Node) is
            use type Parameters.P_Set;
            use type Types.Kind;

            Name     : constant String := Get (P, "name");
            Where    : constant String := Get (P, "in");
            Style    : constant String := Get (P, "style");
            Explode  : constant Node_Access := Get (P, "explode", K_Boolean);
            Schema   : constant Node_Access := Get (P, "schema");
            Required : constant Boolean := Is_True (P, "required");
         begin
            if Name = "" then
               Error (P, "name expected");

            elsif Where = "header"
              and then Characters.Handling.To_Lower (Name)
                       in "accept" | "content-type" | "authorization"
            then
               --  To be ignored, OAS 4.8.12.2
               return;

            elsif Where not in "path" | "query" then
               if Required then
                  Error
                    (P, "only the parameters in path or query are supported");
               else
                  Warning (P, "parameter " & Name & " ignored");
                  return;
               end if;

            elsif Schema = null then
               Error (P, "schema expected");

            elsif Style /= ""
              and then Style /= (if Where = "path" then "simple" else "form")
            then
               Error (P, "style " & Style & " not supported");

            elsif Where = "path" and then not Required then
               Error (P, "a parameter of the path must be required");
            end if;

            Check_Name (P, Name);

            if Where = "path" then
               if Strings.Fixed.Index (Path, '{' & Name & '}') = 0 then
                  Error (P, "parameter " & Name & " not found in the path");
               end if;

               Count := Count + 1;
            end if;

            declare
               Param : Parameters.Parameter :=
                         To_Parameter
                           (Name, Schema.all, Proc,
                            Required => Required,
                            Top      => True);
               E     : Parameters.P_Set;
            begin
               if Param.Mode = Types.K_Array then
                  E := Param.P;

                  if E /= null
                    and then E.Mode in Types.K_Record | Types.K_Array
                  then
                     Error
                       (P, "an object is only supported in the body");

                  elsif not Param.Is_Set then
                     --  An array in the query, its items are sent separately
                     --  and nothing is sent if it is empty.

                     if Where = "path" then
                        Error (P, "an array is not supported in the path");

                     elsif Explode /= null and then not Explode.Is_True then
                        Error (P, "an array without explode not supported");
                     end if;

                     Param := To_Optional (Param);
                  end if;

               elsif Param.Mode = Types.K_Record then
                  Error (P, "an object is only supported in the body");
               end if;

               Append
                 (P, Result, Param,
                  (if Where = "path"
                   then WSDL2AWS.Generator.In_Path
                   else WSDL2AWS.Generator.In_Query));
            end;
         end Add;

      begin
         if Shared /= null then
            for F of Shared.Fields loop
               if Own = null
                 or else not (for some G of Own.Fields =>
                                Is_Same
                                  (Resolve (F.Value).all,
                                   Resolve (G.Value).all))
               then
                  Add (Resolve (F.Value).all);
               end if;
            end loop;
         end if;

         if Own /= null then
            for F of Own.Fields loop
               Add (Resolve (F.Value).all);
            end loop;
         end if;

         if Count /= Strings.Fixed.Count (Path, "{") then
            Error (N, "a parameter of the path is not described");
         end if;
      end Get_Parameters;

      --------------
      -- Get_Path --
      --------------

      function Get_Path (Path : Node; Name : String) return String is
         Base   : constant String :=
                    AWS.URL.Abs_Path (AWS.URL.Parse (To_String (Location)));
         Last   : Natural := Base'Last;
         Result : constant String := AWS.URL.Decode_Path (Name);
      begin
         if Name = "" or else Name (Name'First) /= '/' then
            Error (Path, "a path must start with a slash");

         elsif Strings.Fixed.Count (Name, "/")
           /= Strings.Fixed.Count (Result, "/")
           or else Strings.Fixed.Count (Name, "{")
             /= Strings.Fixed.Count (Result, "{")
           or else Strings.Fixed.Index (Result, """") /= 0
         then
            Error (Path, "character not supported in a path");
         end if;

         --  The path is appended to the URL of the server, OAS 4.8.8

         while Last >= Base'First and then Base (Last) = '/' loop
            Last := Last - 1;
         end loop;

         return Base (Base'First .. Last) & Result;
      end Get_Path;

      -------------------
      -- Get_Reference --
      -------------------

      function Get_Reference (Ref : String; From : Node) return Node_Access is

         function Unescape (Name : String) return String;
         --  Decode a token of the pointer, RFC 6901, 4 and 6

         --------------
         -- Unescape --
         --------------

         function Unescape (Name : String) return String is
            Result : Unbounded_String := +AWS.URL.Decode_Path (Name);

            procedure Replace (Code, By : String);

            -------------
            -- Replace --
            -------------

            procedure Replace (Code, By : String) is
               K : Natural := Index (Result, Code);
            begin
               while K /= 0 loop
                  Replace_Slice (Result, K, K + Code'Length - 1, By);
                  K := Index (Result, Code, K + 1);
               end loop;
            end Replace;

         begin
            Replace ("~1", "/");
            Replace ("~0", "~");
            return To_String (Result);
         end Unescape;

         N     : Node_Access := Document;
         First : Positive := Ref'First + 2;
         Last  : Natural;
      begin
         if Ref'Length < 3
           or else Ref (Ref'First .. Ref'First + 1) /= "#/"
         then
            Error (From, "reference " & Ref & " not supported");
         end if;

         while First <= Ref'Last loop
            Last := Strings.Fixed.Index (Ref, "/", First);
            Last := (if Last = 0 then Ref'Last else Last - 1);

            declare
               Name : constant String := Unescape (Ref (First .. Last));
            begin
               if N.Mode = K_Array then
                  N := (if Name /= ""
                          and then Name'Length < 6
                          and then (for all C of Name => C in '0' .. '9')
                          and then Natural'Value (Name)
                                   < Natural (N.Fields.Length)
                        then N.Fields (Natural'Value (Name) + 1).Value
                        else null);
               else
                  N := Get (N.all, Name);
               end if;
            end;

            if N = null then
               Error (From, "reference " & Ref & " not found");
            end if;

            First := Last + 2;
         end loop;

         return N;
      end Get_Reference;

      ----------------
      -- Get_Server --
      ----------------

      procedure Get_Server is
         Servers : constant Node_Access :=
                     Get (Document.all, "servers", K_Array);
      begin
         if Endpoint /= "" then
            Location := +Endpoint;

         elsif Servers /= null and then not Servers.Fields.Is_Empty then
            declare
               Server    : constant not null Node_Access :=
                             Servers.Fields.First_Element.Value;
               Variables : constant Node_Access :=
                             Get (Server.all, "variables", K_Object);
               K         : Natural;
            begin
               Location := +Get (Server.all, "url");

               --  Use the default values of the variables, OAS 4.8.6

               if Variables /= null then
                  for V of Variables.Fields loop
                     K := Index (Location, "{" & To_String (V.Name) & "}");

                     if K /= 0 then
                        Replace_Slice
                          (Location, K, K + Length (V.Name) + 1,
                           Get (V.Value.all, "default"));
                     end if;
                  end loop;
               end if;

               if Index (Location, "{") /= 0 then
                  Error
                    (Server.all, "variable without value in the URL");
               end if;
            end;
         end if;

         --  An URL can be relative, "/" is the default

         if Location = Null_Unbounded_String
           or else Element (Location, 1) = '/'
         then
            Location := "http://localhost" & Location;
         end if;
      end Get_Server;

      ----------------------
      -- Get_Service_Name --
      ----------------------

      procedure Get_Service_Name is
         Info : constant Node_Access := Get (Document.all, "info", K_Object);
      begin
         if Service /= "" then
            Service_Name := +Service;

         elsif Info /= null then
            Service_Name := +Get (Info.all, "title");

            --  A dash is used by ada2openapi for the child units

            if not Is_Identifier
              (Strings.Fixed.Translate
                 (To_String (Service_Name),
                  Strings.Maps.To_Mapping ("-", "_")))
              and then Service_Name /= ""
            then
               Service_Name := +To_Identifier (To_String (Service_Name));
            end if;
         end if;

         if not Is_Identifier
           (Strings.Fixed.Translate
              (To_String (Service_Name), Strings.Maps.To_Mapping ("-", "_")))
         then
            raise OpenAPI_Error
              with "'" & To_String (Service_Name) & "' cannot be used as"
                & " service name, consider using option -s";
         end if;
      end Get_Service_Name;

      --------------
      -- Get_Type --
      --------------

      function Get_Type (Name : String) return Types.Object is
         Dot : constant Natural :=
                 Strings.Fixed.Index (Name, ".", Strings.Backward);
      begin
         return Types.Create
           (Name (Dot + (if Dot = 0 then Name'First else 1) .. Name'Last),
            SOAP.WSDL.Name_Spaces.Get
              (SOAP.WSDL.Name_Spaces.Get (Name_Space_Value (Name))));
      end Get_Type;

      -------------------
      -- Get_Type_Name --
      -------------------

      function Get_Type_Name (S : Node; Default : String) return String is
         Path   : constant String := To_String (S.Path);
         Result : Unbounded_String := +Default;
         Count  : Positive := 1;
      begin
         if Type_Names.Contains (Path) then
            return Type_Names (Path);
         end if;

         while Type_Keys.Contains
           (Characters.Handling.To_Lower (To_String (Result)))
         loop
            Count := Count + 1;

            declare
               Img : constant String := Count'Image;
            begin
               Result := +(Default & '_' & Img (Img'First + 1 .. Img'Last));
            end;
         end loop;

         Type_Keys.Insert
           (Characters.Handling.To_Lower (To_String (Result)));
         Type_Names.Insert (Path, To_String (Result));

         return To_String (Result);
      end Get_Type_Name;

      ------------------
      -- Is_Character --
      ------------------

      function Is_Character (Name : String; S : Node) return Boolean is

         procedure Ignore (Message : String) is null;

      begin
         if Name /= "Character" or else Get_Kind (S) /= "string" then
            return False;
         end if;

         return Get_Simple_Type (S, Ignore'Access).Constraints.Length = 1;
      end Is_Character;

      ------------------
      -- Is_Composite --
      ------------------

      function Is_Composite (S : Node) return Boolean is
         N     : Schema := (S'Unrestricted_Access, False);
         Count : Natural := 0;
      begin
         loop
            declare
               Ref : constant String := Get (N.S.all, "$ref");
            begin
               exit when Ref = "";

               Count := Count + 1;

               if Count > Max_Depth then
                  Error (S, "recursive reference");
               end if;

               N := Normalize (Get_Reference (Ref, N.S.all).all);
            end;
         end loop;

         return Get_Kind (N.S.all) in "object" | "array"
           or else Is_Enumeration (N.S.all);
      end Is_Composite;

      ----------------------
      -- Name_Space_Value --
      ----------------------

      function Name_Space_Value (Name : String) return String is
         Dot  : constant Natural :=
                  Strings.Fixed.Index (Name, ".", Strings.Backward);
         Unit : constant String :=
                  (if Dot = 0
                   then ""
                   else '_' & To_Identifier (Name (Name'First .. Dot - 1)));
      begin
         return SOAP.Name_Space.Value (SOAP.Name_Space.AWS)
           & Strings.Fixed.Translate
               (To_String (Service_Name) & "_REST" & Unit,
                Strings.Maps.To_Mapping (".-", "__"))
           & "_pkg/";
      end Name_Space_Value;

      ---------------------
      -- Named_Parameter --
      ---------------------

      function Named_Parameter
        (Name, Type_Name : String;
         S               : Node) return Parameters.Parameter
      is
         use all type Types.Kind;

         Typ : constant Types.Object := Get_Type (Type_Name);

         function Build_Array return Parameters.Parameter;

         function Build_Derived return Parameters.Parameter;

         function Build_Enumeration return Parameters.Parameter;

         function Build_Record return Parameters.Parameter;

         procedure Warn (Message : String);
         --  Display a warning for this schema

         -----------------
         -- Build_Array --
         -----------------

         function Build_Array return Parameters.Parameter is
            P     : Parameters.Parameter (K_Array);
            D     : Types.Definition (K_Array);
            Items : constant Node_Access := Get (S, "items");
            Min   : constant Node_Access := Get (S, "minItems", K_Number);
            Max   : constant Node_Access := Get (S, "maxItems", K_Number);
         begin
            if Items = null then
               Error (S, "items expected");
            end if;

            P.Name      := +Name;
            P.Elmt_Name := +Name;
            P.Typ       := Typ;
            P.Length    := 0;

            if Min /= null and then Max /= null
              and then Image (Min.all) = Image (Max.all)
            then
               P.Length := Natural'Value (Image (Max.all));

            elsif Max /= null
              or else (Min /= null and then Image (Min.all) /= "0")
            then
               Warning (S, "size of the array not checked");
            end if;

            declare
               E : constant Parameters.Parameter :=
                     To_Parameter
                       ("Item", Items.all, Type_Name, Item => True);
            begin
               if E.Mode = K_Array then
                  Error (Items.all, "array of arrays not supported");
               end if;

               D.Ref    := Typ;
               D.E_Type := E.Typ;
               D.E_Name := +"item";
               P.E_Typ  := E.Typ;

               Types.Register (D);

               if not SOAP.WSDL.Is_Standard (Types.Name (E.Typ)) then
                  Parameters.Append (P.P, E);
               end if;
            end;

            return P;
         end Build_Array;

         -------------------
         -- Build_Derived --
         -------------------

         function Build_Derived return Parameters.Parameter is
            P   : Parameters.Parameter (K_Derived);
            D   : Types.Definition (K_Derived);
            Ref : constant String := Get (S, "$ref");
         begin
            P.Name      := +Name;
            P.Elmt_Name := +Name;
            P.Typ       := Typ;
            D.Ref       := Typ;

            if Ref = "" then
               declare
                  T : Simple_Type := Get_Simple_Type (S, Warn'Access);
               begin
                  if SOAP.WSDL."=" (T.XSD, SOAP.WSDL.P_B64)
                    and then not Ada_Spec
                  then
                     T.XSD := SOAP.WSDL.P_String;
                     Warning (S, "the value must be encoded in Base64");
                  end if;

                  D.Constraints := T.Constraints;
                  D.Parent := Standard_Type (T.XSD);
               end;

            else
               --  The constraints next to a reference are in addition to the
               --  ones of the referenced schema, OAS 4.8.23.

               declare
                  Parent : constant Parameters.Parameter :=
                             To_Parameter
                               (Name, S, Type_Name);
               begin
                  if Parent.Mode not in K_Derived then
                     Error
                       (S,
                        "only a reference to a number or a string is supported"
                        & " here");
                  end if;

                  Get_Constraints (S, D.Constraints);
                  D.Parent := Parent.Typ;
               end;
            end if;

            Types.Register (D);

            return P;
         end Build_Derived;

         -----------------------
         -- Build_Enumeration --
         -----------------------

         function Build_Enumeration return Parameters.Parameter is
            use type Types.E_Node_Access;

            P      : Parameters.Parameter (K_Enumeration);
            D      : Types.Definition (K_Enumeration);
            Values : constant not null Node_Access :=
                       Get (S, "enum", K_Array);
            Last   : Types.E_Node_Access;
         begin
            P.Name      := +Name;
            P.Elmt_Name := +Name;
            P.Typ       := Typ;
            D.Ref       := Typ;

            for V of Values.Fields loop
               if V.Value.Mode = K_Null then
                  goto Next_Value;
               end if;

               declare
                  New_Node : constant Types.E_Node_Access :=
                               new Types.E_Node'(V.Value.Value, null);
               begin
                  if Last = null then
                     D.E_Def := New_Node;
                  else
                     Last.Next := New_Node;
                  end if;

                  Last := New_Node;
               end;

               <<Next_Value>>
            end loop;

            Types.Register (D);

            return P;
         end Build_Enumeration;

         ------------------
         -- Build_Record --
         ------------------

         function Build_Record return Parameters.Parameter is
            P          : Parameters.Parameter (K_Record);
            D          : Types.Definition (K_Record);
            Additional : constant Node_Access :=
                           Get (S, "additionalProperties");
         begin
            if Node_Access'(Get (S, "properties")) = null then
               --  The value would be lost
               Error (S, "object without properties not supported");

            elsif Additional /= null and then Additional.Mode = K_Object then
               Warning (S, "additional properties ignored");
            end if;

            P.Name       := +Name;
            P.Elmt_Name  := +Name;
            P.Typ        := Typ;
            P.P          := To_Parameters (S, Type_Name);
            D.Ref        := Typ;
            D.Has_Choice := False;

            Types.Register (D);

            return P;
         end Build_Record;

         ----------
         -- Warn --
         ----------

         procedure Warn (Message : String) is
         begin
            Warning (S, Message);
         end Warn;

      begin
         if Enclosing.Contains (Type_Name) then
            Error (S, "recursive schema not supported");
         end if;

         Enclosing.Insert (Type_Name);

         if Get_Kind (S) in "object" | "array"
           and then Has_Unchecked_Keyword (S)
         then
            Warn ("a condition on the value is not checked");
         end if;

         return P : constant Parameters.Parameter :=
           (if Get (S, "$ref") /= "" then Build_Derived
            elsif Is_Enumeration (S) then Build_Enumeration
            elsif Is_Character (Type_Name, S)
            then (K_Simple,
                  Name      => +Name,
                  Elmt_Name => +Name,
                  Typ       => Build_Derived.Typ,
                  others    => <>)
            elsif Get_Kind (S) = "object" then Build_Record
            elsif Get_Kind (S) = "array" then Build_Array
            else Build_Derived)
         do
            Enclosing.Delete (Type_Name);
         end return;
      end Named_Parameter;

      ---------------
      -- Normalize --
      ---------------

      function Normalize (S : Node; Depth : Natural := 0) return Schema is

         function First (List : Node) return not null Node_Access is
           (List.Fields.First_Element.Value);

         function Has (N : Node; Name : String) return Boolean is
           (Node_Access'(Get (N, Name)) /= null);

         function Is_Null (N : Node) return Boolean is
           (N.Mode = K_Object
            and then
              ((Has (N, "type") and then Get (N, "type").Mode = K_String
                and then Get_Kind (N) = "null")
               or else
                 (Has (N, "enum")
                  and then (for all V of Get (N, "enum", K_Array).Fields =>
                              V.Value.Mode = K_Null))));
         --  Returns True if null is the only value for the schema N

         function Is_Restriction (N : Node) return Boolean is
           (N.Mode = K_Object
            and then not Has (N, "type")
            and then not Has (N, "$ref")
            and then not Has (N, "properties")
            and then not Has (N, "items")
            and then not Has (N, "enum")
            and then not Has (N, "allOf")
            and then not Has (N, "anyOf")
            and then not Has (N, "oneOf"));
         --  Returns True if there is no type in N, this is a condition on the
         --  values described by the enclosing schema.

         function Merge (Parts : Node) return not null Node_Access;
         --  Returns the object having the properties of S and of all Parts

         procedure Select_Schema (Name : String);
         --  Replace the result by the single schema described by Name, which
         --  is anyOf or oneOf.

         procedure Set (Name : String; Value : not null Node_Access);
         --  Set a field of the result

         procedure Use_Schema (N : Node);
         --  Replace the result by N

         function Text (Value : String) return not null Node_Access is
           (new Node'(K_String, S.Path, +Value));

         Result : Schema :=
                    (S'Unrestricted_Access, Is_True (S, "nullable"));

         -----------
         -- Merge --
         -----------

         function Merge (Parts : Node) return not null Node_Access is

            Properties : Field_Vectors.Vector;
            Required   : Field_Vectors.Vector;

            procedure Add (N : Node);
            --  Add the properties of N

            procedure Add_Part (Part : Node; Count : Natural);
            --  Add the properties of the schema Part

            ---------
            -- Add --
            ---------

            procedure Add (N : Node) is
               P : constant Node_Access := Get (N, "properties", K_Object);
               R : constant Node_Access := Get (N, "required", K_Array);
            begin
               if P /= null then
                  for F of P.Fields loop
                     --  Use the last definition, this is generally a more
                     --  specific one.

                     for K in reverse 1 .. Properties.Last_Index loop
                        if Properties (K).Name = F.Name then
                           Properties.Delete (K);
                        end if;
                     end loop;

                     Properties.Append (F);
                  end loop;
               end if;

               if R /= null then
                  Required.Append (R.Fields);
               end if;
            end Add;

            --------------
            -- Add_Part --
            --------------

            procedure Add_Part (Part : Node; Count : Natural) is
               N   : constant Node_Access := Normalize (Part, Count + 1).S;
               Ref : constant String := Get (N.all, "$ref");
            begin
               if Ref /= "" then
                  Add_Part (Get_Reference (Ref, Part).all, Count + 1);

               elsif Get_Kind (N.all) not in "object" | "" then
                  Error (Part, "only the objects are supported in allOf");

               else
                  Add (N.all);
               end if;
            end Add_Part;

         begin
            for P of Parts.Fields loop
               Add_Part (P.Value.all, Depth);
            end loop;

            Add (S);

            return new Node'
              (K_Object, S.Path,
               [Field'(+"type", Text ("object")),
                Field'(+"properties",
                       new Node'(K_Object, S.Path, Properties)),
                Field'(+"required",
                       new Node'(K_Array, S.Path, Required))]);
         end Merge;

         -------------------
         -- Select_Schema --
         -------------------

         procedure Select_Schema (Name : String) is
            List  : constant Node_Access :=
                      Get (Result.S.all, Name, K_Array);
            Other : Node_Access;
            Count : Natural := 0;
         begin
            if List = null then
               return;
            end if;

            for A of List.Fields loop
               if Is_Null (A.Value.all) then
                  Result.Nullable := True;

               elsif Is_Restriction (A.Value.all) then
                  Warning (List.all, "condition on the values not checked");

               else
                  Count := Count + 1;
                  Other := A.Value;
               end if;
            end loop;

            if Count = 1 and then not Has (S, "properties") then
               Use_Schema (Other.all);

            elsif Count /= 0 then
               Error (List.all, "keyword " & Name & " not supported");
            end if;
         end Select_Schema;

         ---------
         -- Set --
         ---------

         procedure Set (Name : String; Value : not null Node_Access) is
            Copy : Field_Vectors.Vector := Result.S.Fields;
         begin
            for K in reverse 1 .. Copy.Last_Index loop
               if Copy (K).Name = Name then
                  Copy.Delete (K);
               end if;
            end loop;

            Copy.Append (Field'(+Name, Value));

            Result.S := new Node'(K_Object, Result.S.Path, Copy);
         end Set;

         ----------------
         -- Use_Schema --
         ----------------

         procedure Use_Schema (N : Node) is
            Other : constant Schema := Normalize (N, Depth + 1);
         begin
            Result.S        := Other.S;
            Result.Nullable := Result.Nullable or else Other.Nullable;
         end Use_Schema;

         List  : Node_Access;
         Kind  : Node_Access;
         Count : Natural := 0;

      begin
         if Depth > Max_Depth then
            Error (S, "recursive schema not supported");

         elsif S.Mode /= K_Object then
            Error (S, "schema not supported, an object is expected");

         elsif Has (S, "$ref") then
            return Result;
         end if;

         Select_Schema ("anyOf");
         Select_Schema ("oneOf");

         List := Get (Result.S.all, "allOf", K_Array);

         if List /= null and then not List.Fields.Is_Empty then
            if List.Fields.Last_Index = 1
              and then not Has (S, "properties")
              and then not Has (S, "required")
            then
               --  Often used to add a description to a reference
               Use_Schema (First (List.all).all);
            else
               Result.S := Merge (List.all);
            end if;
         end if;

         if Has (Result.S.all, "$ref") then
            return Result;
         end if;

         --  A list of types is accepted if this is only for the null value

         Kind := Get (Result.S.all, "type");

         if Kind /= null and then Kind.Mode = K_Array then
            declare
               Single : Node_Access;
            begin
               for T of Kind.Fields loop
                  if Image (T.Value.all) = "null" then
                     Result.Nullable := True;
                  else
                     Count  := Count + 1;
                     Single := T.Value;
                  end if;
               end loop;

               if Count /= 1 then
                  Error (Kind.all, "more than one type not supported");
               end if;

               Set ("type", Single);
            end;

         elsif Kind = null then
            --  The type is optional, use the one given by the other keywords

            if Has (Result.S.all, "properties") then
               Set ("type", Text ("object"));

            elsif Has (Result.S.all, "items") then
               Set ("type", Text ("array"));

            elsif Is_Enumeration (Result.S.all) then
               Set ("type", Text ("string"));
            end if;
         end if;

         --  The null value of an enumeration

         List := Get (Result.S.all, "enum", K_Array);

         if List /= null
           and then (for some V of List.Fields => V.Value.Mode = K_Null)
         then
            Result.Nullable := True;
         end if;

         return Result;
      end Normalize;

      ---------------------
      -- Parse_Operation --
      ---------------------

      procedure Parse_Operation
        (Method, Template, Path : String; Item, N : Node)
      is

         procedure Get_Body
           (S        : Node;
            Proc     : String;
            Param    : String;
            Required : Boolean;
            Input    : in out Parameters.P_Set);
         --  Append the parameters for the body to Input, S is its schema. If
         --  this is a reference the body is a single parameter, named Param or
         --  after the schema if this is the empty string. Proc is the name of
         --  the operation.

         function Get_Documentation return String;
         --  Returns the description or, if not found, the summary

         function Get_Name return String;
         --  Returns the Ada name of the operation

         function Get_Response return Node_Access;
         --  Returns the schema of the successful response, null if there is no
         --  content. See OAS 4.8.16 (Responses Object).

         --------------
         -- Get_Body --
         --------------

         procedure Get_Body
           (S        : Node;
            Proc     : String;
            Param    : String;
            Required : Boolean;
            Input    : in out Parameters.P_Set)
         is
            use type Parameters.P_Set;

            procedure Append_Content (Name : String);
            --  Append the parameter whose value is the full body

            --------------------
            -- Append_Content --
            --------------------

            procedure Append_Content (Name : String) is
               P         : Parameters.P_Set := Input;
               Is_Unique : Boolean := True;
            begin
               while P /= null loop
                  Is_Unique := Is_Unique
                    and then To_Key (To_String (P.Name)) /= To_Key (Name);
                  P := P.Next;
               end loop;

               Append
                 (S, Input,
                  To_Parameter
                    ((if Is_Unique then Name else Name & "_Body"),
                     S,
                     Context  => Proc,
                     Required => Required,
                     Top      => True),
                  WSDL2AWS.Generator.In_Content);
            end Append_Content;

            Schema : constant Node_Access := Normalize (S).S;
            Ref    : constant String := Get (Schema.all, "$ref");
            P      : Parameters.P_Set;

         begin
            if Param /= "" then
               Append_Content (Param);

            elsif Ref /= "" then
               --  Use the name of the schema without the prefix of its unit

               declare
                  T   : constant String :=
                          Get_Type_Name
                            (Get_Reference (Ref, S).all, "Content");
                  Dot : constant Natural :=
                          Strings.Fixed.Index (T, ".", Strings.Backward);
               begin
                  Append_Content
                    (T ((if Dot = 0 then T'First else Dot + 1) .. T'Last));
               end;

            elsif Get_Kind (Schema.all) /= "object" then
               Append_Content ("Content");

            else
               --  One parameter for each property. The body is optional by
               --  default, OAS 4.8.13.

               if not Required then
                  Warning
                    (S,
                     "the body is required by the generated code");
               end if;

               P := To_Parameters (Schema.all, Proc, Top => True);

               while P /= null loop
                  Append (N, Input, P.all, WSDL2AWS.Generator.In_Body);
                  P := P.Next;
               end loop;
            end if;
         end Get_Body;

         -----------------------
         -- Get_Documentation --
         -----------------------

         function Get_Documentation return String is
            Description : constant String := Get (N, "description");
         begin
            return
              (if Description = "" then Get (N, "summary") else Description);
         end Get_Documentation;

         --------------
         -- Get_Name --
         --------------

         function Get_Name return String is
            Id : constant String := Get (N, "operationId");
         begin
            --  The operationId is optional, OAS 4.8.10

            return To_Identifier
              ((if Id = ""
                then Method & '_'
                     & Strings.Fixed.Trim
                         (Template, Strings.Maps.To_Set ('/'),
                          Strings.Maps.Null_Set)
                else Id));
         end Get_Name;

         ------------------
         -- Get_Response --
         ------------------

         function Get_Response return Node_Access is
            Responses : constant Node_Access := Get (N, "responses", K_Object);
            Status    : Unbounded_String;
            Result    : Node_Access;
            Media     : Unbounded_String := +AWS.MIME.Application_JSON;
            Count     : Natural := 0;
         begin
            --  The responses are optional since OpenAPI 3.1, OAS 4.8.10

            if Responses = null then
               Warning (N, "no response described, no content expected");
               O.Set_Status ("204");
               return null;
            end if;

            --  Use the first successful response which has a content

            for R of Responses.Fields loop
               if Length (R.Name) = 3 and then Element (R.Name, 1) = '2' then
                  Count := Count + 1;

                  if Status = Null_Unbounded_String or else Result = null then
                     declare
                        C : constant Node_Access :=
                              Get_Content (Resolve (R.Value).all);
                     begin
                        if Status = Null_Unbounded_String or else C /= null
                        then
                           Status := R.Name;
                           Result := C;
                           Media  := Media_Type;
                        end if;
                     end;
                  end if;
               end if;
            end loop;

            if Count > 1 then
               Warning
                 (Responses.all,
                  "more than one successful response, " & To_String (Status)
                  & " is used");

            elsif Count = 0 then
               if Node_Access'(Get (Responses.all, "default")) = null then
                  Error (Responses.all, "no successful response");
               end if;

               Result := Get_Content
                 (Resolve (Get (Responses.all, "default")).all);
               Media := Media_Type;
            end if;

            --  Set the status when this is a range (2XX) or the default

            if To_String (Status) in "" | "2XX" | "2xx" then
               Status := +(if Result = null then "204" else "200");

            elsif To_String (Status)
              not in "200" | "201" | "202" | "203" | "204" | "205"
            then
               Error
                 (Responses.all,
                  "status " & To_String (Status) & " not supported");
            end if;

            O.Set_Status (To_String (Status));
            Media_Type := Media;

            return Result;
         end Get_Response;

         Name     : constant String := Get_Name;
         Request  : Node_Access := Get (N, "requestBody", K_Object);
         Schema   : Node_Access;
         Input    : Parameters.P_Set;
         Output   : Parameters.P_Set;

         Request_Type : Unbounded_String := +AWS.MIME.Application_JSON;

      begin
         if Method not in "GET" | "POST" | "PUT" | "PATCH" | "DELETE" then
            Error (N, "method not supported");

         elsif Operations.Contains (To_Key (Name)) then
            Error (N, "more than one operation named " & Name);
         end if;

         O.Set_Route (Method, Path);

         Get_Parameters (N, Item, Path, Name, Input);

         if Request /= null and then Method = "GET" then
            --  It has no defined semantics, RFC 9110, 9.3.1

            Warning (Request.all, "body of a GET request ignored");
            Request := null;
         end if;

         if Request /= null then
            Request := Resolve (Request);
            Schema  := Get_Content (Request.all);

            if Schema = null then
               Error (Request.all, "content expected");
            end if;

            Request_Type := Media_Type;

            Get_Body
              (Schema.all, Name,
               Param    => Get (Request.all, Body_Name),
               Required => Is_True (Request.all, "required"),
               Input    => Input);
         end if;

         Schema := Get_Response;

         O.Set_Media_Type
           (Request  => To_String (Request_Type),
            Response => To_String (Media_Type));

         if Schema /= null then
            Parameters.Append
              (Output,
               To_Parameter
                 (Name & "_Result", Schema.all, "",
                  Top    => True,
                  Output => True));
         end if;

         O.New_Procedure
           (Proc          => Name,
            Documentation => Get_Documentation,
            SOAPAction    => Name,
            Wrapper_Name  => Name,
            Namespace     => SOAP.Name_Space.No_Name_Space,
            Input         => Input,
            Output        => Output,
            Fault         => null);

         Operations.Insert (To_Key (Name));
      end Parse_Operation;

      --------------------------
      -- Register_Name_Spaces --
      --------------------------

      procedure Register_Name_Spaces is

         procedure Register (Name, Value : String);
         --  Register both the name and the value

         procedure Register_Unit (Type_Name : String);
         --  Register the name-space of the given type

         --------------
         -- Register --
         --------------

         procedure Register (Name, Value : String) is
         begin
            SOAP.WSDL.Name_Spaces.Register (Name, Value);
            SOAP.WSDL.Name_Spaces.Register (Value, Name);
         end Register;

         -------------------
         -- Register_Unit --
         -------------------

         procedure Register_Unit (Type_Name : String) is
            Value : constant String := Name_Space_Value (Type_Name);
         begin
            if not Name_Spaces.Contains (Value) then
               Name_Spaces.Insert (Value);

               declare
                  Img : constant String := Name_Spaces.Length'Image;
               begin
                  Register ('n' & Img (Img'First + 1 .. Img'Last), Value);
               end;
            end if;
         end Register_Unit;

         N : Node_Access := Get (Document.all, "components");
      begin
         Register
           (SOAP.Utils.No_NS (SOAP.Name_Space.Name (SOAP.Name_Space.XSD)),
            SOAP.Name_Space.Value (SOAP.Name_Space.XSD));

         if N /= null then
            N := Get (N.all, "schemas");
         end if;

         if N /= null and then N.Mode = K_Object then
            for F of N.Fields loop
               declare
                  Name : constant String := To_String (F.Name);
                  Dot  : constant Natural :=
                           Strings.Fixed.Index (Name, ".", Strings.Backward);
                  Unit : constant Boolean :=
                           Dot > Name'First and then Dot < Name'Last;
               begin
                  Register_Unit
                    (Get_Type_Name
                       (F.Value.all,
                        (if Unit
                         then Name (Name'First .. Dot)
                              & To_Identifier (Name (Dot + 1 .. Name'Last))
                         else To_Identifier (Name))));
               end;
            end loop;
         end if;

         --  For the schemas which have no name

         Register_Unit ("");
      end Register_Name_Spaces;

      -------------
      -- Resolve --
      -------------

      function Resolve
        (N : not null Node_Access) return not null Node_Access
      is
         Result : not null Node_Access := N;
         Count  : Natural := 0;
      begin
         while Get (Result.all, "$ref") /= "" loop
            Count := Count + 1;

            if Count > Max_Depth then
               Error (N.all, "recursive reference");
            end if;

            Result := Get_Reference (Get (Result.all, "$ref"), N.all);
         end loop;

         return Result;
      end Resolve;

      -----------------
      -- To_Optional --
      -----------------

      function To_Optional
        (P : Parameters.Parameter) return Parameters.Parameter
      is
         use type Types.Kind;
      begin
         if P.Mode = Types.K_Array then
            return Result : Parameters.Parameter := P do
               Result.Min := 0;
               Result.Max := Positive'Last;
            end return;
         end if;

         declare
            Result : Parameters.Parameter (Types.K_Array);
            D      : Types.Definition (Types.K_Array);
            T_Name : constant String := Types.Name (P.Typ);
            Copy   : Parameters.Parameter := P;
         begin
            Copy.Next := null;

            Result.Name      := P.Name;
            Result.Elmt_Name := P.Elmt_Name;
            Result.Min       := 0;
            Result.Max       := 1;
            Result.Is_Set    := True;
            Result.Length    := 0;
            Result.E_Typ     := P.Typ;

            if SOAP.WSDL.Is_Standard (T_Name) then
               Result.Typ := Get_Type (T_Name & "_Set");
            else
               Result.Typ := Types.Create (T_Name & "_Set", Types.NS (P.Typ));
               Parameters.Append (Result.P, Copy);
            end if;

            D.Ref    := Result.Typ;
            D.E_Type := P.Typ;
            D.E_Name := +"item";
            Types.Register (D);

            return Result;
         end;
      end To_Optional;

      ------------------
      -- To_Parameter --
      ------------------

      function To_Parameter
        (Name     : String;
         S        : Node;
         Context  : String;
         Required : Boolean := True;
         Top      : Boolean := False;
         Item     : Boolean := False;
         Output   : Boolean := False) return Parameters.Parameter
      is
         use type SOAP.WSDL.Parameter_Type;
         use type Types.Kind;

         N           : Schema := Normalize (S);
         Is_Optional : Boolean := not Required or else N.Nullable;

         function Build return Parameters.Parameter;
         --  Returns the parameter without looking at Is_Optional

         procedure Warn (Message : String);
         --  Display a warning for this schema

         -----------
         -- Build --
         -----------

         function Build return Parameters.Parameter is
            Type_Name : Unbounded_String;
            Count     : Natural := 0;
         begin
            --  Search the schema which has the name of the type

            while Get (N.S.all, "$ref") /= "" loop
               declare
                  Ref    : constant String := Get (N.S.all, "$ref");
                  Target : constant Node_Access :=
                             Get_Reference (Ref, N.S.all);
                  Copy   : constant Schema := Normalize (Target.all);
               begin
                  Is_Optional := Is_Optional or else Copy.Nullable;

                  Type_Name := +Get_Type_Name
                    (Target.all,
                     (if Context = "" then "" else Context & '_')
                      & To_Identifier (Name));

                  --  A reference to another type is a derived type, but this
                  --  is not possible for a composite one.

                  exit when Get (Copy.S.all, "$ref") /= ""
                    and then not Is_Composite (Copy.S.all);

                  if Get (Copy.S.all, "$ref") = "" then
                     N := Copy;
                     exit;
                  end if;

                  if Count > Max_Depth then
                     Error (S, "recursive reference");
                  end if;

                  Count := Count + 1;
                  N := Copy;
               end;
            end loop;

            if Type_Name /= Null_Unbounded_String then
               return Named_Parameter
                 (Name, To_String (Type_Name),
                  (if Get (N.S.all, "$ref") = ""
                   then N.S.all
                   else Normalize
                          (Get_Reference
                             (Get (N.S.all, "$ref"), N.S.all).all).S.all));

            elsif Get_Kind (N.S.all) in "object" | "array"
              or else Is_Enumeration (N.S.all)
            then
               return Named_Parameter
                 (Name,
                  Get_Type_Name
                    (S,
                     (if Context = "" then "" else Context & '_')
                      & To_Identifier (Name)),
                  N.S.all);
            end if;

            declare
               T : Simple_Type := Get_Simple_Type (N.S.all, Warn'Access);
            begin
               if T.XSD = SOAP.WSDL.P_B64
                 and then not Ada_Spec
                 and then (not Top or else Is_Optional)
               then
                  T.XSD := SOAP.WSDL.P_String;
                  Warning (S, "the value must be encoded in Base64");
               end if;

               Check_Range
                 (Name, N.S.all, T.Constraints,
                  Required => not Is_Optional,
                  Top      => Top and not Output);

               return
                 (Types.K_Simple,
                  Name      => +Name,
                  Elmt_Name => +Name,
                  Typ       => Standard_Type (T.XSD),
                  others    => <>);
            end;
         end Build;

         ----------
         -- Warn --
         ----------

         procedure Warn (Message : String) is
         begin
            Warning (S, Message);
         end Warn;

      begin
         Check_Name (S, Name);

         declare
            P : constant Parameters.Parameter := Build;
         begin
            --  The size is not checked when decoding the array

            if P.Mode = Types.K_Array and then P.Length /= 0 then
               if Top and not Output then
                  O.Add_Check
                    ("Natural (" & To_Identifier (Name) & ".Length) "
                     & (if Is_Optional then "not in 0 |" else "/=")
                     & P.Length'Image,
                     Name & ": must have" & P.Length'Image & " items");
               else
                  Warning (S, "size of the array not checked");
               end if;
            end if;

            if not Is_Optional then
               return P;

            elsif Item then
               Warning (S, "null not supported for an item of an array");
               return P;

            else
               return To_Optional (P);
            end if;
         end;
      end To_Parameter;

      -------------------
      -- To_Parameters --
      -------------------

      function To_Parameters
        (S       : Node;
         Context : String;
         Top     : Boolean := False) return Parameters.P_Set
      is
         Properties : constant Node_Access := Get (S, "properties", K_Object);
         Required   : constant Node_Access := Get (S, "required", K_Array);
         Keys       : Name_Sets.Set;
         Result     : Parameters.P_Set;
      begin
         if Properties = null then
            return null;
         end if;

         for P of Properties.Fields loop
            declare
               Name : constant String := To_String (P.Name);
            begin
               if Keys.Contains (To_Key (Name)) then
                  Error
                    (P.Value.all,
                     "more than one property named " & To_Identifier (Name));
               end if;

               Keys.Insert (To_Key (Name));

               Parameters.Append
                 (Result,
                  To_Parameter
                    (Name, P.Value.all, Context,
                     Required => Required /= null
                                 and then (for some R of Required.Fields =>
                                             Image (R.Value.all) = Name),
                     Top      => Top));
            end;
         end loop;

         return Result;
      end To_Parameters;

      -------------
      -- Warning --
      -------------

      procedure Warning (N : Node; Message : String) is
         Text : constant String := To_String (N.Path) & ": " & Message;
      begin
         if not Quiet and then not Warnings.Contains (Text) then
            Warnings.Insert (Text);
            Text_IO.Put_Line ("warning: " & Text);
         end if;
      end Warning;

      Methods : constant Name_Sets.Set :=
                  ["get", "put", "post", "delete", "options", "head", "patch",
                   "trace"];
      --  The fields which are operations, see OAS 4.8.9 (Path Item Object)

      OAS     : constant String := Get (Document.all, "openapi");
      Paths   : constant Node_Access := Get (Document.all, "paths", K_Object);
      Info    : constant Node_Access := Get (Document.all, "info", K_Object);

   begin
      --  The patch version must not be considered, OAS 4.1

      if Strings.Fixed.Head (OAS, 4) not in "3.0." | "3.1." then
         raise OpenAPI_Error
           with Filename & " is not an OpenAPI 3.0 or 3.1 document";
      end if;

      if Paths = null then
         raise OpenAPI_Error with "no path found in " & Filename;
      end if;

      Get_Server;
      Get_Service_Name;
      Register_Name_Spaces;

      declare
         Name : constant String := To_String (Service_Name) & "_REST";
      begin
         O.Start_Service
           (Name               => Name,
            Root_Documentation =>
              (if Info = null then "" else Get (Info.all, "description")),
            Documentation      => "",
            Location           => To_String (Location));

         for P of Paths.Fields loop
            if P.Value.Mode /= K_Object then
               Error (P.Value.all, "object expected");
            end if;

            declare
               Item : constant not null Node_Access := Resolve (P.Value);
            begin
               for F of Item.Fields loop
                  if Methods.Contains (To_String (F.Name)) then
                     begin
                        Parse_Operation
                          (Method   => Characters.Handling.To_Upper
                                         (To_String (F.Name)),
                           Template => To_String (P.Name),
                           Path     => Get_Path
                                         (P.Value.all, To_String (P.Name)),
                           Item     => Item.all,
                           N        => F.Value.all);
                     exception
                        when E : OpenAPI_Error | JSON.Error =>
                           if not Skip then
                              raise;
                           end if;

                           Enclosing.Clear;

                           Warning
                             (F.Value.all,
                              "operation ignored, "
                              & Exceptions.Exception_Message (E));
                     end;
                  end if;
               end loop;
            end;
         end loop;

         if Operations.Is_Empty then
            raise OpenAPI_Error with "no operation found in " & Filename;
         end if;

         O.End_Service (Name);
      end;
   end Parse;

   -------------------
   -- Standard_Type --
   -------------------

   function Standard_Type
     (XSD : SOAP.WSDL.Parameter_Type) return Types.Object
   is
      use type SOAP.WSDL.Parameter_Type;

      Name : constant String :=
               (if XSD = SOAP.WSDL.P_B64
                then SOAP.Types.XML_Base64_Binary
                else SOAP.WSDL.To_XSD (XSD));
      --  To_XSD returns the name of the SOAP encoding for the Base64 type
   begin
      return Types.Create (SOAP.Utils.No_NS (Name), SOAP.Name_Space.XSD);
   end Standard_Type;

   ---------------
   -- To_Regexp --
   ---------------

   function To_Regexp (Pattern : String) return String is
      Result   : Unbounded_String;
      Depth    : Natural := 0;
      In_Class : Boolean := False;
      Start    : Boolean := False;
      Stop     : Boolean := False;
      I        : Positive := Pattern'First;

      function Next return Character is
        (if I < Pattern'Last then Pattern (I + 1) else ASCII.NUL);

   begin
      while I <= Pattern'Last loop
         case Pattern (I) is
            when ASCII.NUL .. ASCII.US | '"' | ASCII.DEL .. Character'Last =>
               return "";

            when '\' =>
               --  The classes (\d), assertions (\b) and characters (\n) are
               --  not known by GNAT.Regexp.

               if In_Class
                 or else Next in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                               | ASCII.NUL
               then
                  return "";
               end if;

               Append (Result, Pattern (I .. I + 1));
               I := I + 1;

            when '[' =>
               if In_Class or else Next = ']' then
                  return "";
               end if;

               In_Class := True;
               Append (Result, '[');

            when ']' =>
               In_Class := False;
               Append (Result, ']');

            when others =>
               if In_Class then
                  Append (Result, Pattern (I));

               elsif Pattern (I) = '^' and then I = Pattern'First then
                  Start := True;

               elsif Pattern (I) = '$' and then I = Pattern'Last then
                  Stop := True;

               elsif Pattern (I) in '^' | '$' | '{' | '}'
                 or else (Pattern (I) = '|' and then Depth = 0)
                 or else (Pattern (I) in '(' | '*' | '+' | '?'
                          and then Next = '?')
               then
                  return "";

               else
                  if Pattern (I) = '(' then
                     Depth := Depth + 1;
                  elsif Pattern (I) = ')' and then Depth > 0 then
                     Depth := Depth - 1;
                  end if;

                  Append (Result, Pattern (I));
               end if;
         end case;

         I := I + 1;
      end loop;

      if Result = Null_Unbounded_String then
         return "";
      end if;

      return R : constant String :=
        (if Start then "" else ".*") & To_String (Result)
        & (if Stop then "" else ".*")
      do
         declare
            Unused : constant GNAT.Regexp.Regexp := GNAT.Regexp.Compile (R);
         begin
            null;
         end;
      end return;

   exception
      when GNAT.Regexp.Error_In_Regexp =>
         return "";
   end To_Regexp;

end OpenAPI2AWS.Parser;
