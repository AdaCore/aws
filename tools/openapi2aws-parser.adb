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
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Numerics.Big_Numbers.Big_Integers;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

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

   Schema_Ref : constant String := "#/components/schemas/";
   --  Prefix of the references to the schemas of the document, OAS 4.8.7

   procedure Error (N : Node; Message : String) with No_Return;
   --  Raises OpenAPI_Error for the given location

   function "+" (Str : String) return Unbounded_String
     renames To_Unbounded_String;

   function Is_Identifier (Name : String) return Boolean;
   --  Returns True if Name can be used as an Ada identifier

   --------------------------
   -- Simple type analysis --
   --------------------------

   type Simple_Type is record
      XSD         : SOAP.WSDL.Parameter_Type;
      Constraints : Types.Constraints_Def;
      --  The constraints which are not implied by the type
   end record;

   function Get_Kind (S : Node) return String;
   --  Returns the type of the schema, the empty string if there is none

   function Get_Simple_Type (S : Node) return Simple_Type
     with Pre => S.Mode = K_Object;
   --  Returns the type for a schema which is not an object, an array, an
   --  enumeration or a reference. See OAS 4.4 (Data Types) for the formats.

   function Is_Constrained (C : Types.Constraints_Def) return Boolean is
     (Types."/=" (C, Types.Constraints_Def'(others => <>)));

   procedure Get_Constraints (S : Node; C : out Types.Constraints_Def);
   --  Get the constraints of the schema

   procedure Check_Schema (S : Node);
   --  Check that there is no unsupported keyword in the schema

   function Is_Enumeration (S : Node) return Boolean is
     (Node_Access'(Get (S, "enum")) /= null);

   function Standard_Type
     (XSD : SOAP.WSDL.Parameter_Type) return Types.Object;
   --  Returns the corresponding standard type

   ------------------
   -- Check_Schema --
   ------------------

   procedure Check_Schema (S : Node) is

      type Keyword is access constant String;

      Unsupported : constant array (Positive range <>) of Keyword :=
                      [new String'("allOf"),
                       new String'("anyOf"),
                       new String'("oneOf"),
                       new String'("not"),
                       new String'("if"),
                       new String'("const"),
                       new String'("multipleOf"),
                       new String'("prefixItems"),
                       new String'("contains"),
                       new String'("uniqueItems"),
                       new String'("patternProperties"),
                       new String'("propertyNames"),
                       new String'("minProperties"),
                       new String'("maxProperties"),
                       new String'("dependentRequired"),
                       new String'("dependentSchemas"),
                       new String'("unevaluatedItems"),
                       new String'("unevaluatedProperties"),
                       new String'("$dynamicRef")];
      --  The keywords of JSON Schema changing the values which are accepted.
      --  The other ones not handled by this tool are annotations.

      Additional : Node_Access;
   begin
      if S.Mode /= K_Object then
         Error (S, "schema not supported, an object is expected");
      end if;

      for K of Unsupported loop
         if Node_Access'(Get (S, K.all)) /= null then
            Error (S, "keyword " & K.all & " not supported");
         end if;
      end loop;

      --  The additional properties are accepted, and ignored, by default

      Additional := Get (S, "additionalProperties");

      if Additional /= null
        and then not (Additional.Mode = K_Boolean and then Additional.Is_True)
      then
         Error (S, "keyword additionalProperties not supported");
      end if;
   end Check_Schema;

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
      C.Min_Exclusive := Get_Number ("exclusiveMinimum");
      C.Max_Exclusive := Get_Number ("exclusiveMaximum");
      C.Pattern       := +Get (S, "pattern");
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

   function Get_Simple_Type (S : Node) return Simple_Type is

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
            else P_String);

      else
         Error (S, "type " & T & " not supported here");
      end if;

      return Result;
   end Get_Simple_Type;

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
      Quiet    : Boolean)
   is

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

      function Get_Schema (Name : String; From : Node) return Node_Access;
      --  Returns the named schema, From is the node with the reference

      function Get_Content (N : Node) return Node_Access;
      --  Returns the schema for the JSON content of a request body or of a
      --  response, see OAS 4.8.14 (Media Type Object). Returns null if there
      --  is no content.

      function Get_Type (Name : String) return Types.Object;
      --  Returns the type for the named schema. The names Unit.Name, as
      --  written by ada2openapi, are using a specific name-space.

      function Is_Character (Name : String; S : Node) return Boolean;
      --  Returns True if S is the schema of the Ada type Character

      function Name_Space_Value (Name : String) return String;
      --  Returns the name-space for the given schema name

      function Named_Parameter
        (Name, Type_Name : String;
         From            : Node) return Parameters.Parameter;
      --  Returns the parameter Name whose type is the named schema, the type
      --  is registered.

      function To_Parameter
        (Name : String;
         S    : Node;
         Top  : Boolean := False) return Parameters.Parameter;
      --  Returns the parameter Name for the schema S. Top is True for a
      --  parameter of an operation.

      function To_Parameters
        (S   : Node;
         Top : Boolean := False) return Parameters.P_Set;
      --  Returns the parameters for all properties of the object S

      procedure Append
        (N        : Node;
         Input    : in out Parameters.P_Set;
         Param    : Parameters.Parameter;
         Location : WSDL2AWS.Generator.Parameter_Location);
      --  Append an input parameter of the operation N

      procedure Check_Range
        (Name : String;
         S    : Node;
         C    : Types.Constraints_Def;
         Top  : Boolean);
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
         Result : in out Parameters.P_Set);
      --  Append the parameters which are not in the body, see OAS 4.8.12
      --  (Parameter Object). N is the operation, Item the enclosing path item
      --  whose parameters are shared by all its operations (OAS 4.8.9). Path
      --  is the template of the path.

      function Get_Path (Path : Node; Name : String) return String;
      --  Returns the full path to be used for the route

      procedure Parse_Operation (Method, Path : String; Item, N : Node);
      --  Parse an operation, see OAS 4.8.10 (Operation Object). Item is the
      --  enclosing path item.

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
         use Characters.Handling;
         use type Parameters.P_Set;

         P    : Parameters.P_Set := Input;
         Copy : Parameters.Parameter := Param;
      begin
         while P /= null loop
            if To_Lower (To_String (P.Name))
              = To_Lower (To_String (Param.Name))
            then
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

      -----------------
      -- Check_Range --
      -----------------

      procedure Check_Range
        (Name : String;
         S    : Node;
         C    : Types.Constraints_Def;
         Top  : Boolean)
      is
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
                 (Condition => Name & ' ' & Operator & ' '
                               & To_String (Bound),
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
         if Content = null or else Content.Fields.Is_Empty then
            return null;
         end if;

         Result := Get (Content.all, AWS.MIME.Application_JSON);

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
            use type Types.Kind;

            Name     : constant String := Get (P, "name");
            Where    : constant String := Get (P, "in");
            Style    : constant String := Get (P, "style");
            Required : constant Node_Access := Get (P, "required", K_Boolean);
            Schema   : constant Node_Access := Get (P, "schema", K_Object);
         begin
            if Node_Access'(Get (P, "$ref")) /= null then
               Error (P, "reference to a parameter not supported");

            elsif Name = "" then
               Error (P, "name expected");

            elsif Where not in "path" | "query" then
               Error (P, "only the parameters in path or query are supported");

            elsif Schema = null then
               Error (P, "schema expected");

            elsif Style /= ""
              and then Style /= (if Where = "path" then "simple" else "form")
            then
               Error (P, "style " & Style & " not supported");

            elsif Required = null or else not Required.Is_True then
               Error (P, "optional parameter not supported");
            end if;

            if Where = "path" then
               if Strings.Fixed.Index (Path, '{' & Name & '}') = 0 then
                  Error (P, "parameter " & Name & " not found in the path");
               end if;

               Count := Count + 1;
            end if;

            declare
               Param : constant Parameters.Parameter :=
                         To_Parameter (Name, Schema.all, Top => True);
            begin
               if Param.Mode in Types.K_Record | Types.K_Array then
                  Error
                    (P, "an object or an array is only supported in the body");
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
                                Is_Same (F.Value.all, G.Value.all))
               then
                  Add (F.Value.all);
               end if;
            end loop;
         end if;

         if Own /= null then
            for F of Own.Fields loop
               Add (F.Value.all);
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

      ----------------
      -- Get_Schema --
      ----------------

      function Get_Schema (Name : String; From : Node) return Node_Access is
         N : Node_Access := Get (Document.all, "components");
      begin
         if N /= null then
            N := Get (N.all, "schemas");
         end if;

         if N /= null then
            N := Get (N.all, Name);
         end if;

         if N = null then
            Error (From, "schema " & Name & " not found");
         end if;

         return N;
      end Get_Schema;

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
            Location := +Get (Servers.Fields.First_Element.Value.all, "url");

            if Index (Location, "{") /= 0 then
               Error (Servers.all, "variables in a server URL not supported");
            end if;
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

            Strings.Unbounded.Translate
              (Service_Name, Strings.Maps.To_Mapping (" .", "__"));
         end if;

         --  A dash is used by ada2openapi for the child units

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

      ------------------
      -- Is_Character --
      ------------------

      function Is_Character (Name : String; S : Node) return Boolean is
      begin
         if Name /= "Character" or else Get_Kind (S) /= "string" then
            return False;
         end if;

         return Get_Simple_Type (S).Constraints.Length = 1;
      end Is_Character;

      ----------------------
      -- Name_Space_Value --
      ----------------------

      function Name_Space_Value (Name : String) return String is
         Dot  : constant Natural :=
                  Strings.Fixed.Index (Name, ".", Strings.Backward);
         Unit : constant String :=
                  (if Dot = 0 then "" else '_' & Name (Name'First .. Dot - 1));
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
         From            : Node) return Parameters.Parameter
      is
         use all type Types.Kind;

         S   : constant not null Node_Access := Get_Schema (Type_Name, From);
         Typ : Types.Object;

         function Build_Array return Parameters.Parameter;

         function Build_Derived return Parameters.Parameter;

         function Build_Enumeration return Parameters.Parameter;

         function Build_Record return Parameters.Parameter;

         -----------------
         -- Build_Array --
         -----------------

         function Build_Array return Parameters.Parameter is
            P     : Parameters.Parameter (K_Array);
            D     : Types.Definition (K_Array);
            Items : constant Node_Access := Get (S.all, "items", K_Object);
            Min   : constant Node_Access := Get (S.all, "minItems", K_Number);
            Max   : constant Node_Access := Get (S.all, "maxItems", K_Number);
         begin
            if Items = null then
               Error (S.all, "items expected");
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
               Error (S.all, "different minItems and maxItems not supported");
            end if;

            declare
               E : constant Parameters.Parameter :=
                     To_Parameter (Name, Items.all);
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
            Ref : constant String := Get (S.all, "$ref");
         begin
            P.Name      := +Name;
            P.Elmt_Name := +Name;
            P.Typ       := Typ;
            D.Ref       := Typ;

            if Ref = "" then
               declare
                  T : constant Simple_Type := Get_Simple_Type (S.all);
               begin
                  D.Constraints := T.Constraints;
                  D.Parent := Standard_Type (T.XSD);
               end;

            else
               --  The constraints next to a reference are in addition to the
               --  ones of the referenced schema, OAS 4.8.23.

               declare
                  Parent : constant Parameters.Parameter :=
                             To_Parameter (Name, S.all);
               begin
                  if Parent.Mode not in K_Derived then
                     Error
                       (S.all,
                        "only a reference to a number or a string is supported"
                        & " here");
                  end if;

                  Get_Constraints (S.all, D.Constraints);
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
                       Get (S.all, "enum", K_Array);
            Last   : Types.E_Node_Access;
         begin
            if Values.Fields.Is_Empty then
               Error (Values.all, "list of values expected");
            end if;

            P.Name      := +Name;
            P.Elmt_Name := +Name;
            P.Typ       := Typ;
            D.Ref       := Typ;

            for V of Values.Fields loop
               if V.Value.Mode /= K_String
                 or else not Is_Identifier (Image (V.Value.all))
               then
                  Error
                    (V.Value.all,
                     "only the values which are Ada identifiers are"
                     & " supported");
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
            end loop;

            Types.Register (D);

            return P;
         end Build_Enumeration;

         ------------------
         -- Build_Record --
         ------------------

         function Build_Record return Parameters.Parameter is
            P : Parameters.Parameter (K_Record);
            D : Types.Definition (K_Record);
         begin
            P.Name       := +Name;
            P.Elmt_Name  := +Name;
            P.Typ        := Typ;
            P.P          := To_Parameters (S.all);
            D.Ref        := Typ;
            D.Has_Choice := False;

            Types.Register (D);

            return P;
         end Build_Record;

         Dot : constant Natural :=
                 Strings.Fixed.Index (Type_Name, ".", Strings.Backward);

      begin
         Check_Schema (S.all);

         if not Is_Identifier
           (Type_Name
              ((if Dot = 0 then Type_Name'First else Dot + 1)
               .. Type_Name'Last))
         then
            Error (S.all, "the name is not a valid Ada identifier");
         end if;

         if Enclosing.Contains (Type_Name) then
            Error (S.all, "recursive schema not supported");
         end if;

         Enclosing.Insert (Type_Name);

         Typ := Get_Type (Type_Name);

         return P : constant Parameters.Parameter :=
           (if Get (S.all, "$ref") /= "" then Build_Derived
            elsif Is_Enumeration (S.all) then Build_Enumeration
            elsif Is_Character (Type_Name, S.all)
            then (K_Simple,
                  Name      => +Name,
                  Elmt_Name => +Name,
                  Typ       => Build_Derived.Typ,
                  others    => <>)
            elsif Get_Kind (S.all) = "object" then Build_Record
            elsif Get_Kind (S.all) = "array" then Build_Array
            else Build_Derived)
         do
            Enclosing.Delete (Type_Name);
         end return;
      end Named_Parameter;

      ---------------------
      -- Parse_Operation --
      ---------------------

      procedure Parse_Operation (Method, Path : String; Item, N : Node) is

         function Get_Documentation return String;
         --  Returns the description or, if not found, the summary

         function Get_Response return Node_Access;
         --  Returns the schema of the successful response, null if there is no
         --  content. See OAS 4.8.16 (Responses Object).

         -----------------------
         -- Get_Documentation --
         -----------------------

         function Get_Documentation return String is
            Description : constant String := Get (N, "description");
         begin
            return
              (if Description = "" then Get (N, "summary") else Description);
         end Get_Documentation;

         ------------------
         -- Get_Response --
         ------------------

         function Get_Response return Node_Access is
            Responses : constant Node_Access := Get (N, "responses", K_Object);
            Result    : Node_Access;
         begin
            if Responses = null then
               Error (N, "responses expected");
            end if;

            for R of Responses.Fields loop
               if Length (R.Name) = 3 and then Element (R.Name, 1) = '2' then
                  if Result /= null then
                     Error
                       (Responses.all,
                        "more than one successful response not supported");

                  elsif R.Name /= "200" and then R.Name /= "204" then
                     Error
                       (R.Value.all,
                        "only 200 and 204 are supported for a successful"
                        & " response");
                  end if;

                  Result := R.Value;
               end if;
            end loop;

            if Result = null then
               Error (Responses.all, "no successful response");
            end if;

            if Node_Access'(Get (Result.all, "$ref")) /= null then
               Error (Result.all, "reference to a response not supported");
            end if;

            return S : constant Node_Access := Get_Content (Result.all) do
               if (S = null) /= (Get (Responses.all, "200") = null) then
                  Error
                    (Result.all,
                     "a content is expected for 200, and only for it");
               end if;
            end return;
         end Get_Response;

         use type Parameters.P_Set;

         Name     : constant String := Get (N, "operationId");
         Request  : constant Node_Access := Get (N, "requestBody", K_Object);
         Required : Node_Access;
         Schema   : Node_Access;
         P        : Parameters.P_Set;
         Input    : Parameters.P_Set;
         Output   : Parameters.P_Set;

      begin
         if not Is_Identifier (Name) then
            Error (N, "operationId must be an Ada identifier");
         end if;

         O.Set_Route (Method, Path);

         Get_Parameters (N, Item, Path, Input);

         if Request /= null then
            if Node_Access'(Get (Request.all, "$ref")) /= null then
               Error
                 (Request.all, "reference to a request body not supported");
            end if;

            --  The body is optional by default, OAS 4.8.13

            Required := Get (Request.all, "required", K_Boolean);

            if Required = null or else not Required.Is_True then
               Warning
                 (Request.all, "the body is required by the generated code");
            end if;

            Schema := Get_Content (Request.all);

            if Schema = null then
               Error (Request.all, "content expected");
            end if;

            Check_Schema (Schema.all);

            if Get_Kind (Schema.all) /= "object" then
               Error (Schema.all, "an object is expected for the body");
            end if;

            P := To_Parameters (Schema.all, Top => True);

            while P /= null loop
               Append (N, Input, P.all, WSDL2AWS.Generator.In_Body);
               P := P.Next;
            end loop;
         end if;

         Schema := Get_Response;

         if Schema /= null then
            Parameters.Append
              (Output, To_Parameter (Name & "_Result", Schema.all));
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
      end Parse_Operation;

      --------------------------
      -- Register_Name_Spaces --
      --------------------------

      procedure Register_Name_Spaces is

         procedure Register (Name, Value : String);
         --  Register both the name and the value

         --------------
         -- Register --
         --------------

         procedure Register (Name, Value : String) is
         begin
            SOAP.WSDL.Name_Spaces.Register (Name, Value);
            SOAP.WSDL.Name_Spaces.Register (Value, Name);
         end Register;

         N     : Node_Access := Get (Document.all, "components");
         Count : Natural := 0;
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
                  Value : constant String :=
                            Name_Space_Value (To_String (F.Name));
               begin
                  if not Name_Spaces.Contains (Value) then
                     Name_Spaces.Insert (Value);
                     Count := Count + 1;

                     declare
                        Img : constant String := Count'Image;
                     begin
                        Register
                          ('n' & Img (Img'First + 1 .. Img'Last), Value);
                     end;
                  end if;
               end;
            end loop;
         end if;
      end Register_Name_Spaces;

      ------------------
      -- To_Parameter --
      ------------------

      function To_Parameter
        (Name : String;
         S    : Node;
         Top  : Boolean := False) return Parameters.Parameter
      is
         use type Types.Kind;

         Ref : constant String := Get (S, "$ref");
      begin
         Check_Schema (S);

         if not Is_Identifier (Name) then
            Error (S, Name & " is not a valid Ada identifier");
         end if;

         if Ref'Length > Schema_Ref'Length
           and then Strings.Fixed.Head (Ref, Schema_Ref'Length) = Schema_Ref
         then
            return P : constant Parameters.Parameter :=
              Named_Parameter
                (Name, Ref (Ref'First + Schema_Ref'Length .. Ref'Last), S)
            do
               --  The size is not checked when decoding the array

               if P.Mode = Types.K_Array and then P.Length /= 0 then
                  if Top then
                     O.Add_Check
                       ("Natural (" & Name & ".Length) /="
                        & P.Length'Image,
                        Name & ": must have" & P.Length'Image & " items");
                  else
                     Warning (S, "size of the array not checked");
                  end if;
               end if;
            end return;

         elsif Ref /= "" then
            Error (S, "only the references " & Schema_Ref & " are supported");

         elsif Is_Enumeration (S)
           or else Get_Kind (S) in "array" | "object"
         then
            Error
              (S, "schema without name not supported, it must be described in "
               & Schema_Ref);
         end if;

         declare
            T : constant Simple_Type := Get_Simple_Type (S);
         begin
            Check_Range (Name, S, T.Constraints, Top);

            return
              (Types.K_Simple,
               Name      => +Name,
               Elmt_Name => +Name,
               Typ       => Standard_Type (T.XSD),
               others    => <>);
         end;
      end To_Parameter;

      -------------------
      -- To_Parameters --
      -------------------

      function To_Parameters
        (S   : Node;
         Top : Boolean := False) return Parameters.P_Set
      is
         Properties : constant Node_Access := Get (S, "properties", K_Object);
         Required   : constant Node_Access := Get (S, "required", K_Array);
         Result     : Parameters.P_Set;
      begin
         if Properties = null then
            return null;
         end if;

         for P of Properties.Fields loop
            if Required = null
              or else not (for some R of Required.Fields =>
                             Image (R.Value.all) = To_String (P.Name))
            then
               Error (P.Value.all, "optional property not supported");
            end if;

            Parameters.Append
              (Result, To_Parameter (To_String (P.Name), P.Value.all, Top));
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

      if Strings.Fixed.Head (OAS, 4) /= "3.1." then
         raise OpenAPI_Error
           with Filename & " is not an OpenAPI 3.1 document";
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

            for F of P.Value.Fields loop
               if Methods.Contains (To_String (F.Name)) then
                  Parse_Operation
                    (Method => Characters.Handling.To_Upper
                                 (To_String (F.Name)),
                     Path   => Get_Path (P.Value.all, To_String (P.Name)),
                     Item   => P.Value.all,
                     N      => F.Value.all);

               elsif F.Name = "$ref" then
                  Error (F.Value.all, "not supported");
               end if;
            end loop;
         end loop;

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

end OpenAPI2AWS.Parser;
