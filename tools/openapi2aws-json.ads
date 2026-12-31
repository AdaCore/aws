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

--  A JSON document as a tree (RFC 8259). The numbers are kept as found in the
--  document as they can be out of the range of the Ada types.

with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

package OpenAPI2AWS.JSON is

   use Ada.Strings.Unbounded;

   Error : exception;
   --  Raised if the document is not valid

   type Kind is (K_Null, K_Boolean, K_Number, K_String, K_Array, K_Object);

   type Node;
   type Node_Access is access constant Node;

   type Field is record
      Name  : Unbounded_String;
      Value : Node_Access;
   end record;

   package Field_Vectors is new Ada.Containers.Vectors (Positive, Field);

   type Node (Mode : Kind) is record
      Path : Unbounded_String;
      --  Location in the document, a JSON pointer (RFC 6901)

      case Mode is
         when K_Null =>
            null;
         when K_Boolean =>
            Is_True : Boolean;
         when K_Number | K_String =>
            Value : Unbounded_String;
         when K_Array | K_Object =>
            Fields : Field_Vectors.Vector;
            --  The names are empty for an array
      end case;
   end record;

   function Load (Filename : String) return not null Node_Access;
   --  Returns the content of the JSON document

   function Get (N : Node; Name : String) return Node_Access;
   --  Returns the value of the given field, null if N is not an object or if
   --  there is no such field.

   function Get
     (N : Node; Name : String; Mode : Kind) return Node_Access
     with Post => Get'Result = null or else Get'Result.Mode = Mode;
   --  As above, raises Error if the value is not of the given kind

   function Get (N : Node; Name : String) return String;
   --  As above for a string, returns the empty string if there is no such
   --  field. Raises Error if this is not a string.

   function Image (N : Node) return String is
     (case N.Mode is
         when K_Boolean           => (if N.Is_True then "true" else "false"),
         when K_Number | K_String => To_String (N.Value),
         when others              => "");
   --  Returns the value of a scalar

   Root_Path : constant String := "#";

end OpenAPI2AWS.JSON;
