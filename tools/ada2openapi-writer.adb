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
with Ada.Characters.Latin_1;
with Ada.Containers.Ordered_Sets;
with Ada.Containers.Vectors;
with Ada.Strings.Fixed;
with Ada.Strings.Maps.Constants;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.MIME;
with AWS.URL;
with AWS.Utils;
with SOAP.Name_Space;
with SOAP.Utils;
with SOAP.WSDL;

with Ada2WSDL.Definitions;
with Ada2WSDL.Options;

package body Ada2OpenAPI.Writer is

   use Ada;
   use Ada.Strings.Unbounded;

   use Ada2WSDL.Definitions;

   LF : Character renames Characters.Latin_1.LF;

   Body_Name : constant String := "x-body-name";
   --  The extension with the name of the parameter when this is the full body,
   --  read by openapi2aws.

   Problem_Name : constant String := "Problem";
   --  Name of the schema describing an error

   Schema_Ref : constant String := "#/components/schemas/";
   --  Prefix of the references to the schemas of the document, OAS 4.8.7

   function "-" (S : Unbounded_String) return String
      renames To_String;

   --  JSON document under construction. The names are the ones of the fields
   --  of the enclosing object, they must be empty inside an array.

   package Document is

      procedure Open_Object (Name : String := "");
      procedure Close_Object;

      procedure Open_Array (Name : String := "");
      procedure Close_Array;

      procedure Add (Name, Value : String);
      --  Add a string

      procedure Add_Token (Name, Value : String);
      --  Add a number or a boolean

      function Content return Unbounded_String;
      --  Returns the text of the document

   end Document;

   package Index_Sets is new Ada.Containers.Ordered_Sets (Positive);

   Used : Index_Sets.Set;
   --  The indexes in List of the types needed to describe the operations. The
   --  parser also records types which are not used by any routine.

   function Component_Name (T : Definition) return String
     with Pre => T.Def_Mode /= Routine;
   --  Returns the name of the schema for the given type. This is its name if
   --  no other type used has this name and is prefixed by its unit otherwise.
   --  A dot is allowed in the names of the components, see OAS 4.8.7.

   function Find (XSD_Name : String) return Positive;
   --  Returns the index in List of a type given its name with prefix. Raises
   --  Spec_Error if not found.

   function Is_Standard (XSD_Name : String) return Boolean is
     (SOAP.Utils.NS (XSD_Name) = "xsd");
   --  Returns True if this is not a type described in the document

   procedure Mark_Used (First : Parameter_Access);
   --  Add into Used all the types referenced by the given parameters

   type Operation is record
      Index  : Positive;
      --  Index in List of the routine
      Method : Unbounded_String;
      Path   : Unbounded_String;
      --  The path as written in the document, that is encoded and with the
      --  names of the parameters in curly brackets (OAS 3.2).
      Key    : Unbounded_String;
      --  As above without the names of the parameters
   end record;

   package Operation_Vectors is new Containers.Vectors (Positive, Operation);

   function Get_Operation (Index : Positive) return Operation
     with Pre => List.all (Index).Def_Mode = Routine;
   --  Returns the route of a routine, either the one of its annotation or the
   --  default one. Raises Spec_Error if the annotation is not valid.

   procedure Check_Route
     (Operations : Operation_Vectors.Vector; O : Operation);
   --  Raises Spec_Error if the route of O conflicts with one of Operations

   function Name_In_Path (O : Operation; P : Parameter) return String;
   --  Returns the name of the parameter as found in the path of the operation,
   --  the empty string if it is not in the path. The names are compared as in
   --  Ada, so ignoring the casing.

   function Is_In_Path (O : Operation; P : Parameter) return Boolean is
     (Name_In_Path (O, P) /= "");

   function Has_Body (O : Operation) return Boolean is
     (To_String (O.Method) in "POST" | "PUT" | "PATCH");
   --  Returns True if the parameters not in the path are in the body, they are
   --  in the query otherwise. A body has no defined semantics for GET and
   --  DELETE (RFC 9110, 9.3.1 and 9.3.5).

   procedure Write_Operation (O : Operation);
   --  Write the operation, see OAS 4.8.10 (Operation Object)

   procedure Write_Parameters (O : Operation);
   --  Write the parameters which are not in the body, see OAS 4.8.12
   --  (Parameter Object).

   procedure Write_Problem;
   --  Write the schema for the errors, see RFC 9457, 3.1

   procedure Write_Properties (First : Parameter_Access);
   --  Write the content of the schema for an object having the given
   --  properties, see OAS 4.8.24 (Schema Object).

   procedure Write_Schema (T : Definition)
     with Pre => T.Def_Mode /= Routine;
   --  Write the schema for the given type, see OAS 4.8.24 (Schema Object)

   procedure Write_Summary (Text : String);
   --  Write the summary of an operation and, if there is more than one
   --  sentence in Text, its description, see OAS 4.8.10.

   procedure Write_Type
     (P             : not null Parameter_Access;
      Min, Max, Len : String := "");
   --  Write the content of the schema for the type of P, either a standard one
   --  or a reference, with the optional constraints. The formats int32, int64,
   --  float and double are defined by OAS 4.4 (Data Types) and the others by
   --  JSON Schema.

   -----------------
   -- Check_Route --
   -----------------

   procedure Check_Route
     (Operations : Operation_Vectors.Vector; O : Operation)
   is
      procedure Error (Other : Operation; Message : String) with No_Return;

      -----------
      -- Error --
      -----------

      procedure Error (Other : Operation; Message : String) is
      begin
         raise Ada2WSDL.Spec_Error
           with -List.all (O.Index).Location & "route " & (-O.Method) & ' '
             & (-O.Path) & Message & (-List.all (Other.Index).Name) & '.';
      end Error;

   begin
      for Other of Operations loop
         if Other.Key = O.Key then
            if Other.Method = O.Method then
               Error (Other, " already used by ");

            elsif Other.Path /= O.Path then
               --  Such paths are identical and so invalid, OAS 4.8.8

               Error (Other, " has not the same parameter names as ");
            end if;
         end if;
      end loop;
   end Check_Route;

   --------------------
   -- Component_Name --
   --------------------

   function Component_Name (T : Definition) return String is

      NS   : constant String := -T.NS;
      Name : constant String := -T.Name;

      function Same_Name (Left, Right : String) return Boolean is
        (Characters.Handling.To_Lower (Left)
         = Characters.Handling.To_Lower (Right));
      --  Names differing only by the casing are the same in Ada

      function Unit_Name return String;
      --  Returns the name of the unit corresponding to NS, that is A.B for
      --  http://soapaws/A_pkg/B_pkg/.

      ---------------
      -- Unit_Name --
      ---------------

      function Unit_Name return String is
         Root   : constant String :=
                    SOAP.Name_Space.Value (SOAP.Name_Space.AWS);
         Suffix : constant String := "_pkg/";
         Result : Unbounded_String;
         First  : Positive := NS'First;
         Last   : Natural;
      begin
         if Strings.Fixed.Head (NS, Root'Length) = Root then
            First := @ + Root'Length;
         end if;

         loop
            Last := Strings.Fixed.Index (NS, Suffix, First);
            exit when Last = 0;

            Append (Result, NS (First .. Last - 1) & '.');
            First := Last + Suffix'Length;
         end loop;

         return -Result;
      end Unit_Name;

      Unique : Boolean := not Same_Name (Name, Problem_Name);

   begin
      for K of Used loop
         if Same_Name (-List.all (K).Name, Name)
           and then -List.all (K).NS /= NS
         then
            Unique := False;
         end if;
      end loop;

      return (if Unique then Name else Unit_Name & Name);
   end Component_Name;

   --------------
   -- Document --
   --------------

   package body Document is

      package Levels is new Containers.Vectors (Positive, Boolean);

      Text     : Unbounded_String;
      Is_Empty : Levels.Vector;
      --  For each object or array being written, whether it is still empty

      procedure Close (C : Character);
      --  Close the current object or array

      procedure Start (Name : String);
      --  Start a new item, write the separator, indentation and name

      function Image (Value : String) return String;
      --  Returns the JSON string for Value, see RFC 8259, 7

      ---------
      -- Add --
      ---------

      procedure Add (Name, Value : String) is
      begin
         Add_Token (Name, Image (Value));
      end Add;

      ---------------
      -- Add_Token --
      ---------------

      procedure Add_Token (Name, Value : String) is
      begin
         Start (Name);
         Append (Text, Value);
      end Add_Token;

      -----------
      -- Close --
      -----------

      procedure Close (C : Character) is
         Empty : constant Boolean := Is_Empty.Last_Element;
      begin
         Is_Empty.Delete_Last;

         if not Empty then
            Append (Text, LF & Strings.Fixed."*"
                            (2 * Natural (Is_Empty.Length), ' '));
         end if;

         Append (Text, C);
      end Close;

      -----------------
      -- Close_Array --
      -----------------

      procedure Close_Array is
      begin
         Close (']');
      end Close_Array;

      ------------------
      -- Close_Object --
      ------------------

      procedure Close_Object is
      begin
         Close ('}');
      end Close_Object;

      -------------
      -- Content --
      -------------

      function Content return Unbounded_String is (Text);

      -----------
      -- Image --
      -----------

      function Image (Value : String) return String is
         Result : Unbounded_String;
      begin
         for C of Value loop
            case C is
               when '"' | '\' =>
                  Append (Result, '\' & C);
               when LF =>
                  Append (Result, "\n");
               when Character'Val (0) .. Character'Val (9)
                  | Character'Val (11) .. Character'Val (31)
                  =>
                  Append
                    (Result,
                     "\u00" & AWS.Utils.Hex (Character'Pos (C), Width => 2));
               when others =>
                  Append (Result, C);
            end case;
         end loop;

         return '"' & (-Result) & '"';
      end Image;

      ----------------
      -- Open_Array --
      ----------------

      procedure Open_Array (Name : String := "") is
      begin
         Start (Name);
         Append (Text, '[');
         Is_Empty.Append (True);
      end Open_Array;

      -----------------
      -- Open_Object --
      -----------------

      procedure Open_Object (Name : String := "") is
      begin
         Start (Name);
         Append (Text, '{');
         Is_Empty.Append (True);
      end Open_Object;

      -----------
      -- Start --
      -----------

      procedure Start (Name : String) is
      begin
         if not Is_Empty.Is_Empty then
            if not Is_Empty.Last_Element then
               Append (Text, ',');
            end if;

            Is_Empty.Replace_Element (Is_Empty.Last_Index, False);

            Append (Text, LF & Strings.Fixed."*"
                            (2 * Natural (Is_Empty.Length), ' '));
         end if;

         if Name /= "" then
            Append (Text, Image (Name) & ": ");
         end if;
      end Start;

   end Document;

   ----------
   -- Find --
   ----------

   function Find (XSD_Name : String) return Positive is
      NS   : constant String := NS_Value (SOAP.Utils.NS (XSD_Name));
      Name : constant String := SOAP.Utils.No_NS (XSD_Name);
   begin
      for K in List.First_Index .. List.Last_Index loop
         if List.all (K).Def_Mode /= Routine
           and then -List.all (K).Name = Name
           and then -List.all (K).NS = NS
         then
            return K;
         end if;
      end loop;

      raise Ada2WSDL.Spec_Error with "no definition found for type " & Name;
   end Find;

   -------------------
   -- Get_Operation --
   -------------------

   function Get_Operation (Index : Positive) return Operation is

      R     : Definition renames List.all (Index);
      Route : constant String := -R.Route;

      procedure Error (Message : String) with No_Return;

      function Has_Parameter (Name : String) return Boolean;
      --  Returns True if the routine has the given parameter

      Result : Operation :=
                 (Index  => Index,
                  Method => To_Unbounded_String ("POST"),
                  others => <>);

      procedure Add_Segment (Segment : String);
      --  Add a segment of the path

      -----------------
      -- Add_Segment --
      -----------------

      procedure Add_Segment (Segment : String) is
      begin
         Append (Result.Path, '/');
         Append (Result.Key, '/');

         if Strings.Fixed.Index
              (Segment, Strings.Maps.To_Set ("{}")) = 0
         then
            Append (Result.Path, AWS.URL.Encode (Segment));
            Append (Result.Key, AWS.URL.Encode (Segment));

         elsif Segment'Length < 3
           or else Segment (Segment'First) /= '{'
           or else Segment (Segment'Last) /= '}'
         then
            Error ("a parameter must be a full segment of the path");

         else
            declare
               Name : constant String :=
                        Segment (Segment'First + 1 .. Segment'Last - 1);
            begin
               if not Has_Parameter (Name) then
                  Error ("there is no parameter " & Name);

               elsif Name_In_Path (Result, Parameter'
                       (Name => To_Unbounded_String (Name), others => <>))
                       /= ""
               then
                  Error ("parameter " & Name & " is more than once");
               end if;

               Append (Result.Path, Segment);
               Append (Result.Key, "{}");
            end;
         end if;
      end Add_Segment;

      -----------
      -- Error --
      -----------

      procedure Error (Message : String) is
      begin
         raise Ada2WSDL.Spec_Error
           with -R.Location & "wrong route """ & Route & """, " & Message
             & '.';
      end Error;

      -------------------
      -- Has_Parameter --
      -------------------

      function Has_Parameter (Name : String) return Boolean is
         use Characters.Handling;

         P : Parameter_Access := R.Parameters;
      begin
         while P /= null loop
            if To_Lower (-P.Name) = To_Lower (Name) then
               return True;
            end if;

            P := P.Next;
         end loop;

         return False;
      end Has_Parameter;

      Space : constant Natural := Strings.Fixed.Index (Route, " ");
      First : Positive;
      Last  : Natural;

   begin
      if Route = "" then
         Add_Segment (-Ada2WSDL.Options.WS_Name);
         Add_Segment (-R.Name);
         return Result;
      end if;

      if Space = 0
        or else Route (Route'First .. Space - 1)
                  not in "GET" | "POST" | "PUT" | "PATCH" | "DELETE"
      then
         Error ("GET, POST, PUT, PATCH or DELETE and a path are expected");

      elsif Space = Route'Last or else Route (Space + 1) /= '/' then
         Error ("the path must start with a slash");

      elsif Strings.Fixed.Index
              (Route, Strings.Maps.To_Set (" ?#%\"""), Space + 1) /= 0
      then
         --  In particular the path is not encoded

         Error ("character not allowed in the path");
      end if;

      Result.Method := To_Unbounded_String (Route (Route'First .. Space - 1));

      First := Space + 2;

      loop
         Last := Strings.Fixed.Index (Route, "/", First);
         exit when Last = 0;
         Add_Segment (Route (First .. Last - 1));
         First := Last + 1;
      end loop;

      Add_Segment (Route (First .. Route'Last));

      return Result;
   end Get_Operation;

   ---------------
   -- Mark_Used --
   ---------------

   procedure Mark_Used (First : Parameter_Access) is
      P : Parameter_Access := First;
      K : Positive;
   begin
      while P /= null loop
         if not Is_Standard (-P.XSD_Name) then
            K := Find (-P.XSD_Name);

            if not Used.Contains (K) then
               Used.Insert (K);

               if List.all (K).Def_Mode /= Enumeration then
                  Mark_Used (List.all (K).Parameters);
               end if;
            end if;
         end if;

         P := P.Next;
      end loop;
   end Mark_Used;

   ------------------
   -- Name_In_Path --
   ------------------

   function Name_In_Path (O : Operation; P : Parameter) return String is
      use Characters.Handling;

      Path  : constant String := -O.Path;
      First : constant Natural :=
                Strings.Fixed.Index
                  (To_Lower (Path), '{' & To_Lower (-P.Name) & '}');
   begin
      return (if First = 0
              then ""
              else Path (First + 1 .. First + Length (P.Name)));
   end Name_In_Path;

   -----------
   -- Write --
   -----------

   procedure Write (Filename, Server, API_Version : String) is

      Service    : constant String := -Ada2WSDL.Options.WS_Name;

      Operations : Operation_Vectors.Vector;
      File       : Text_IO.File_Type;

   begin
      for K in List.First_Index .. List.Last_Index loop
         if List.all (K).Def_Mode = Routine then
            Mark_Used (List.all (K).Parameters);
            Mark_Used (List.all (K).Return_Type);

            declare
               O : constant Operation := Get_Operation (K);
            begin
               Check_Route (Operations, O);
               Operations.Append (O);
            end;
         end if;
      end loop;

      --  The fields of the document are described in OAS 4.8.1

      Document.Open_Object;
      Document.Add ("openapi", OAS_Version);

      Document.Open_Object ("info");
      Document.Add ("title", Service);
      Document.Add ("version", API_Version);
      Document.Close_Object;

      if Server /= "" then
         Document.Open_Array ("servers");
         Document.Open_Object;
         Document.Add ("url", Server);
         Document.Close_Object;
         Document.Close_Array;
      end if;

      --  A path is appended to the URL of the server, OAS 4.8.8

      Document.Open_Object ("paths");

      --  The operations having the same path are in the same object, see OAS
      --  4.8.9 (Path Item Object).

      for K in Operations.First_Index .. Operations.Last_Index loop
         if not (for some J in Operations.First_Index .. K - 1 =>
                   Operations (J).Path = Operations (K).Path)
         then
            Document.Open_Object (-Operations (K).Path);

            for O of Operations loop
               if O.Path = Operations (K).Path then
                  Write_Operation (O);
               end if;
            end loop;

            Document.Close_Object;
         end if;
      end loop;

      Document.Close_Object;

      Document.Open_Object ("components");
      Document.Open_Object ("schemas");

      for K of Used loop
         Write_Schema (List.all (K));
      end loop;

      Write_Problem;

      Document.Close_Object;
      Document.Close_Object;

      Document.Close_Object;

      --  The file is created only now to not have a partial document if an
      --  error is found.

      Text_IO.Create (File, Text_IO.Out_File, Filename);
      Text_IO.Put_Line (File, -Document.Content);
      Text_IO.Close (File);
   end Write;

   ---------------------
   -- Write_Operation --
   ---------------------

   procedure Write_Operation (O : Operation) is

      procedure Open_Content (MIME : String);
      --  Open the objects up to the schema of a content of the given type

      procedure Close_Content;
      --  Close the objects opened above

      R     : Definition renames List.all (O.Index);

      First : Parameter_Access;
      Last  : Parameter_Access;
      --  The parameters in the body

      function Is_Record_Body return Boolean is
        (R.Route /= Null_Unbounded_String
         and then First.Next = null
         and then not Is_Standard (-First.XSD_Name)
         and then List.all (Find (-First.XSD_Name)).Def_Mode = Structure)
        with Pre => First /= null;
      --  Returns True if the body is the record itself, and not an object with
      --  a property for each parameter. This is not done for the default route
      --  whose body is always such an object.

      -------------------
      -- Close_Content --
      -------------------

      procedure Close_Content is
      begin
         for K in 1 .. 3 loop
            Document.Close_Object;
         end loop;
      end Close_Content;

      ------------------
      -- Open_Content --
      ------------------

      procedure Open_Content (MIME : String) is
      begin
         Document.Open_Object ("content");
         Document.Open_Object (MIME);
         Document.Open_Object ("schema");
      end Open_Content;

   begin
      Document.Open_Object (Characters.Handling.To_Lower (-O.Method));
      Document.Add ("operationId", -R.Name);

      Write_Summary (-R.Documentation);

      Write_Parameters (O);

      if Has_Body (O) then
         declare
            P : Parameter_Access := R.Parameters;
         begin
            while P /= null loop
               if not Is_In_Path (O, P.all) then
                  declare
                     Copy : constant Parameter_Access :=
                              new Parameter'(P.all with delta Next => null);
                  begin
                     if Last = null then
                        First := Copy;
                     else
                        Last.Next := Copy;
                     end if;

                     Last := Copy;
                  end;
               end if;

               P := P.Next;
            end loop;
         end;
      end if;

      if First /= null then
         --  The body is not required by default, OAS 4.8.13

         Document.Open_Object ("requestBody");
         Document.Add_Token ("required", "true");

         if Is_Record_Body then
            --  The name of the parameter would be lost, it is recorded with an
            --  extension (OAS 4.9).

            Document.Add (Body_Name, -First.Name);
         end if;

         Open_Content (AWS.MIME.Application_JSON);

         if Is_Record_Body then
            Write_Type (First);
         else
            Write_Properties (First);
         end if;

         Close_Content;
         Document.Close_Object;
      end if;

      --  The successful response and, for all other cases, a default one, OAS
      --  4.8.16 (Responses Object).

      Document.Open_Object ("responses");

      if R.Return_Type = null then
         --  No content, RFC 9110, 15.3.5

         Document.Open_Object ("204");
         Document.Add ("description", "Success");
         Document.Close_Object;

      else
         Document.Open_Object ("200");
         Document.Add ("description", "Success");
         Open_Content (AWS.MIME.Application_JSON);
         Write_Type (R.Return_Type);
         Close_Content;
         Document.Close_Object;
      end if;

      Document.Open_Object ("default");
      Document.Add ("description", "Error");
      Open_Content (AWS.MIME.Application_Problem_JSON);
      Document.Add ("$ref", Schema_Ref & Problem_Name);
      Close_Content;
      Document.Close_Object;

      Document.Close_Object;

      Document.Close_Object;
   end Write_Operation;

   ----------------------
   -- Write_Parameters --
   ----------------------

   procedure Write_Parameters (O : Operation) is
      R       : Definition renames List.all (O.Index);
      P       : Parameter_Access := R.Parameters;
      Is_Open : Boolean := False;
   begin
      while P /= null loop
         if Is_In_Path (O, P.all) or else not Has_Body (O) then
            --  A structure or an array has no obvious representation in a URL

            if not Is_Standard (-P.XSD_Name)
              and then
                List.all (Find (-P.XSD_Name)).Def_Mode in Structure | Table
            then
               raise Ada2WSDL.Spec_Error
                 with -R.Location & "parameter " & (-P.Name)
                   & " cannot be in the URL, this is a record or an array.";
            end if;

            if not Is_Open then
               Document.Open_Array ("parameters");
               Is_Open := True;
            end if;

            --  The names of the parameters in the path must be the ones of the
            --  path, OAS 4.8.12.

            Document.Open_Object;

            if Is_In_Path (O, P.all) then
               Document.Add ("name", Name_In_Path (O, P.all));
               Document.Add ("in", "path");
            else
               Document.Add ("name", -P.Name);
               Document.Add ("in", "query");
            end if;

            Document.Add_Token ("required", "true");
            Document.Open_Object ("schema");
            Write_Type (P);
            Document.Close_Object;
            Document.Close_Object;
         end if;

         P := P.Next;
      end loop;

      if Is_Open then
         Document.Close_Array;
      end if;
   end Write_Parameters;

   -------------------
   -- Write_Problem --
   -------------------

   procedure Write_Problem is

      procedure Add_Property (Name, Of_Type : String; Format : String := "");
      --  Add a property of the given type

      ------------------
      -- Add_Property --
      ------------------

      procedure Add_Property
        (Name, Of_Type : String; Format : String := "") is
      begin
         Document.Open_Object (Name);
         Document.Add ("type", Of_Type);

         if Format /= "" then
            Document.Add ("format", Format);
         end if;

         Document.Close_Object;
      end Add_Property;

   begin
      Document.Open_Object (Problem_Name);
      Document.Add ("type", "object");
      Document.Open_Object ("properties");
      Add_Property ("type", "string", "uri-reference");
      Add_Property ("title", "string");
      Add_Property ("status", "integer");
      Add_Property ("detail", "string");
      Add_Property ("instance", "string", "uri-reference");
      Document.Close_Object;
      Document.Close_Object;
   end Write_Problem;

   ----------------------
   -- Write_Properties --
   ----------------------

   procedure Write_Properties (First : Parameter_Access) is
      P : Parameter_Access;
   begin
      Document.Add ("type", "object");

      if First /= null then
         Document.Open_Array ("required");

         P := First;

         while P /= null loop
            Document.Add ("", -P.Name);
            P := P.Next;
         end loop;

         Document.Close_Array;

         Document.Open_Object ("properties");

         P := First;

         while P /= null loop
            Document.Open_Object (-P.Name);
            Write_Type (P);
            Document.Close_Object;
            P := P.Next;
         end loop;

         Document.Close_Object;
      end if;
   end Write_Properties;

   ------------------
   -- Write_Schema --
   ------------------

   procedure Write_Schema (T : Definition) is
      P : Parameter_Access := T.Parameters;
   begin
      Document.Open_Object (Component_Name (T));

      case T.Def_Mode is
         when Structure =>
            Write_Properties (P);

         when Table =>
            Document.Add ("type", "array");
            Document.Open_Object ("items");
            Write_Type (P);
            Document.Close_Object;

            if T.Length /= 0 then
               --  A constrained array

               Document.Add_Token ("minItems", AWS.Utils.Image (T.Length));
               Document.Add_Token ("maxItems", AWS.Utils.Image (T.Length));
            end if;

         when Simple_Type =>
            Write_Type (P, -T.Min, -T.Max, -T.Len);

         when Enumeration =>
            Document.Add ("type", "string");
            Document.Open_Array ("enum");

            while P /= null loop
               Document.Add ("", -P.Name);
               P := P.Next;
            end loop;

            Document.Close_Array;

         when Routine =>
            null;
      end case;

      Document.Close_Object;
   end Write_Schema;

   -------------------
   -- Write_Summary --
   -------------------

   procedure Write_Summary (Text : String) is
      use type Strings.Maps.Character_Set;

      Blank  : constant Strings.Maps.Character_Set :=
                 Strings.Maps.Constants.Control_Set
                 or Strings.Maps.To_Set (' ');
      Doc    : constant String := Strings.Fixed.Trim (Text, Blank, Blank);
      Line   : String := Doc;
      Period : Natural;
      Last   : Natural;
   begin
      if Doc = "" then
         return;
      end if;

      --  The summary is the first sentence, on a single line. An empty line
      --  also ends a sentence.

      Last := Strings.Fixed.Index (Doc, LF & LF);

      if Last = 0 then
         Last := Doc'Last;
      else
         Last := @ - 1;
      end if;

      Strings.Fixed.Translate
        (Line, Strings.Maps.To_Mapping ([1 => LF], " "));

      Period := Strings.Fixed.Index (Line (Line'First .. Last), ". ");

      if Period = 0 then
         Period := (if Line (Last) = '.' then Last else Last + 1);
      end if;

      Document.Add ("summary", Line (Line'First .. Period - 1));

      if Period < Doc'Last then
         Document.Add ("description", Doc);
      end if;
   end Write_Summary;

   ----------------
   -- Write_Type --
   ----------------

   procedure Write_Type
     (P             : not null Parameter_Access;
      Min, Max, Len : String := "")
   is

      procedure Add_Number
        (Format : String := "";
         First  : String := "";
         Last   : String := "";
         Kind   : String := "integer");
      --  Write a numeric type with the range First .. Last, if set

      procedure Add_Range (First, Last : String);
      --  Write the minimum and maximum, the constraints given by Min and Max
      --  take precedence.

      procedure Add_String (Key, Value : String);
      --  Write a string with the given additional field

      ----------------
      -- Add_Number --
      ----------------

      procedure Add_Number
        (Format : String := "";
         First  : String := "";
         Last   : String := "";
         Kind   : String := "integer") is
      begin
         Document.Add ("type", Kind);

         if Format /= "" then
            Document.Add ("format", Format);
         end if;

         Add_Range (First, Last);
      end Add_Number;

      ---------------
      -- Add_Range --
      ---------------

      procedure Add_Range (First, Last : String) is
         F : constant String :=
               Strings.Fixed.Trim
                 ((if Min = "" then First else Min), Strings.Both);
         L : constant String :=
               Strings.Fixed.Trim
                 ((if Max = "" then Last else Max), Strings.Both);
      begin
         if F /= "" then
            Document.Add_Token ("minimum", F);
         end if;

         if L /= "" then
            Document.Add_Token ("maximum", L);
         end if;
      end Add_Range;

      ----------------
      -- Add_String --
      ----------------

      procedure Add_String (Key, Value : String) is
      begin
         Document.Add ("type", "string");
         Document.Add (Key, Value);
      end Add_String;

      Ada_Name : constant String :=
                   Characters.Handling.To_Lower (-P.Type_Name);
      XSD_Name : constant String := -P.XSD_Name;

   begin
      if not Is_Standard (XSD_Name) then
         --  A type described in the document. The constraints, if any, are
         --  applied in addition to the ones of the referenced schema: in a
         --  schema the keywords next to $ref are not ignored, OAS 4.8.23.

         Document.Add
           ("$ref",
            Schema_Ref & Component_Name (List.all (Find (XSD_Name))));
         Add_Range ("", "");

      else
         case SOAP.WSDL.To_Type (XSD_Name) is
            when SOAP.WSDL.P_Long =>
               Add_Number ("int64");

            when SOAP.WSDL.P_Int =>
               --  The standard subtypes have no equivalent in XSD

               Add_Number
                 ("int32",
                  First => (if Ada_Name = "natural" then "0"
                            elsif Ada_Name = "positive" then "1"
                            else ""));

            when SOAP.WSDL.P_Integer =>
               Add_Number;

            when SOAP.WSDL.P_Short =>
               Add_Number (First => "-32768", Last => "32767");

            when SOAP.WSDL.P_Byte =>
               Add_Number (First => "-128", Last => "127");

            when SOAP.WSDL.P_Unsigned_Long =>
               Add_Number (First => "0", Last => "18446744073709551615");

            when SOAP.WSDL.P_Unsigned_Int =>
               Add_Number (First => "0", Last => "4294967295");

            when SOAP.WSDL.P_Unsigned_Short =>
               Add_Number (First => "0", Last => "65535");

            when SOAP.WSDL.P_Unsigned_Byte =>
               Add_Number (First => "0", Last => "255");

            when SOAP.WSDL.P_Float =>
               Add_Number ("float", Kind => "number");

            when SOAP.WSDL.P_Double =>
               Add_Number ("double", Kind => "number");

            when SOAP.WSDL.P_Decimal =>
               Add_Number (Kind => "number");

            when SOAP.WSDL.P_Boolean =>
               Document.Add ("type", "boolean");

            when SOAP.WSDL.P_String
               | SOAP.WSDL.P_Normalized_String
               | SOAP.WSDL.P_Token
               | SOAP.WSDL.P_Character
               =>
               Document.Add ("type", "string");

            when SOAP.WSDL.P_Date_Time =>
               Add_String ("format", "date-time");

            when SOAP.WSDL.P_Date =>
               Add_String ("format", "date");

            when SOAP.WSDL.P_Time =>
               Add_String ("format", "time");

            when SOAP.WSDL.P_Duration =>
               Add_String ("format", "duration");

            when SOAP.WSDL.P_Any_URI =>
               Add_String ("format", "uri-reference");

            when SOAP.WSDL.P_B64 =>
               Add_String ("contentEncoding", "base64");

            when SOAP.WSDL.P_Any_Type =>
               --  No constraint
               null;
         end case;
      end if;

      if Len /= "" then
         Document.Add_Token ("minLength", Len);
         Document.Add_Token ("maxLength", Len);
      end if;
   end Write_Type;

end Ada2OpenAPI.Writer;
