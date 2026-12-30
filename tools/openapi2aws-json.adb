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

with Ada.Streams.Stream_IO;

with GNATCOLL.Buffer;
with GNATCOLL.JSON;

with AWS.Translator;

package body OpenAPI2AWS.JSON is

   use Ada.Streams;

   use all type GNATCOLL.JSON.JSON_Parser_Event_Kind;

   function Escape (Name : String) return String;
   --  Returns Name as a part of a JSON pointer (RFC 6901, 3)

   function Read_File (Filename : String) return String;
   --  Returns the content of the file

   ------------
   -- Escape --
   ------------

   function Escape (Name : String) return String is
      Result : Unbounded_String;
   begin
      for C of Name loop
         case C is
            when '~'    => Append (Result, "~0");
            when '/'    => Append (Result, "~1");
            when others => Append (Result, C);
         end case;
      end loop;

      return To_String (Result);
   end Escape;

   ---------
   -- Get --
   ---------

   function Get (N : Node; Name : String) return Node_Access is
   begin
      if N.Mode = K_Object then
         for F of N.Fields loop
            if F.Name = Name then
               return F.Value;
            end if;
         end loop;
      end if;

      return null;
   end Get;

   function Get
     (N : Node; Name : String; Mode : Kind) return Node_Access
   is
      Result : constant Node_Access := Get (N, Name);
   begin
      if Result /= null and then Result.Mode /= Mode then
         raise Error
           with To_String (Result.Path) & ": "
             & (case Mode is
                   when K_Null    => "null",
                   when K_Boolean => "boolean",
                   when K_Number  => "number",
                   when K_String  => "string",
                   when K_Array   => "array",
                   when K_Object  => "object")
             & " expected";
      end if;

      return Result;
   end Get;

   function Get (N : Node; Name : String) return String is
      Result : constant Node_Access := Get (N, Name, K_String);
   begin
      return (if Result = null then "" else To_String (Result.Value));
   end Get;

   ----------
   -- Load --
   ----------

   function Load (Filename : String) return not null Node_Access is

      Reader : GNATCOLL.Buffer.Reader :=
                 GNATCOLL.Buffer.Open_String (Read_File (Filename));
      Parser : GNATCOLL.JSON.JSON_Parser;

      function Load_Value
        (E    : GNATCOLL.JSON.JSON_Parser_Event;
         Path : String) return not null Node_Access;
      --  Returns the value starting with E

      ----------------
      -- Load_Value --
      ----------------

      function Load_Value
        (E    : GNATCOLL.JSON.JSON_Parser_Event;
         Path : String) return not null Node_Access
      is
         P : constant Unbounded_String := To_Unbounded_String (Path);
      begin
         case E.Kind is
            when NULL_VALUE =>
               return new Node'(K_Null, P);

            when TRUE_VALUE | FALSE_VALUE =>
               return new Node'(K_Boolean, P, E.Kind = TRUE_VALUE);

            when INTEGER_VALUE | NUMBER_VALUE =>
               return new Node'
                 (K_Number, P,
                  To_Unbounded_String (Reader.Token (E.First, E.Last)));

            when STRING_VALUE =>
               return new Node'
                 (K_String, P,
                  To_Unbounded_String
                    (String'(GNATCOLL.JSON.Decode_As_String (E, Reader))));

            when ARRAY_START =>
               declare
                  Fields : Field_Vectors.Vector;
               begin
                  loop
                     declare
                        V : constant GNATCOLL.JSON.JSON_Parser_Event :=
                              Parser.Parse_Next (Reader);
                        N : constant String := Fields.Length'Image;
                     begin
                        exit when V.Kind = ARRAY_END;

                        Fields.Append
                          (Field'
                             (Null_Unbounded_String,
                              Load_Value
                                (V, Path & '/' & N (N'First + 1 .. N'Last))));
                     end;
                  end loop;

                  return new Node'(K_Array, P, Fields);
               end;

            when OBJECT_START =>
               declare
                  Fields : Field_Vectors.Vector;
               begin
                  loop
                     declare
                        K : constant GNATCOLL.JSON.JSON_Parser_Event :=
                              Parser.Parse_Next (Reader);
                     begin
                        exit when K.Kind = OBJECT_END;

                        declare
                           Name : constant String :=
                                    GNATCOLL.JSON.Decode_As_String (K, Reader);
                        begin
                           if (for some F of Fields => F.Name = Name) then
                              raise Error
                                with Path & ": duplicate field " & Name;
                           end if;

                           Fields.Append
                             (Field'
                                (To_Unbounded_String (Name),
                                 Load_Value
                                   (Parser.Parse_Next (Reader),
                                    Path & '/' & Escape (Name))));
                        end;
                     end;
                  end loop;

                  return new Node'(K_Object, P, Fields);
               end;

            when ARRAY_END | OBJECT_END | VALUE_SEP | NAME_SEP | DOC_END =>
               raise Error with Path & ": value expected";
         end case;
      end Load_Value;

      Result : Node_Access;

   begin
      Result := Load_Value (Parser.Parse_Next (Reader), Root_Path);

      if Parser.Parse_Next (Reader).Kind /= DOC_END then
         raise Error with "unexpected text after the document";
      end if;

      return Result;

   exception
      when GNATCOLL.JSON.Invalid_JSON_Stream =>
         raise Error with Filename & " is not a valid JSON document";
   end Load;

   ---------------
   -- Read_File --
   ---------------

   function Read_File (Filename : String) return String is
      File : Stream_IO.File_Type;
   begin
      Stream_IO.Open (File, Stream_IO.In_File, Filename);

      declare
         Content : Stream_Element_Array
                     (1 .. Stream_Element_Offset (Stream_IO.Size (File)));
         Last    : Stream_Element_Offset;
      begin
         Stream_IO.Read (File, Content, Last);
         Stream_IO.Close (File);

         return AWS.Translator.To_String (Content (1 .. Last));
      end;

   exception
      when Stream_IO.Name_Error =>
         raise Error with "cannot open " & Filename;
   end Read_File;

end OpenAPI2AWS.JSON;
