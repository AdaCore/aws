------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                     Copyright (C) 2003-2026, AdaCore                     --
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

--  Record the definitions (routines and types) found while parsing an Ada
--  spec. This is independent of the document to be generated.

with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Vectors;
with Ada.Strings.Hash;
with Ada.Strings.Unbounded;

package Ada2WSDL.Definitions is

   use Ada.Strings.Unbounded;

   type Type_Data is record
      NS       : Unbounded_String;
      Name     : Unbounded_String;
      Min, Max : Unbounded_String;
      Len      : Unbounded_String;
   end record;

   -------------
   -- Routine --
   -------------

   procedure Start_Routine
     (NS, Name, Comment : String;
      Documentation     : String := "";
      Route             : String := "";
      Location          : String := "");
   --  Must be called when a new routine named Name has been parsed in the
   --  Ada spec file. Comment is displayed before the procedure name.
   --  Documentation is the comment found in the spec, UTF-8 encoded. Route is
   --  the text of the REST annotation, as found in the spec. Location is the
   --  one of the routine, to be used in the error messages.

   procedure New_Formal (NS, Var_Name, Var_Type : String);
   --  Must be called for each formal parameter parsed. This new formal
   --  parameter will be added into the current routine definition created by
   --  Start_Routine.

   procedure Return_Type (NS, Name, Spec_Name : String);
   --  Must be called when a returned type (for a function) has been
   --  parsed. It is fine to not call this routine, for example if current
   --  routine is a procedure there is no need to call it.

   ------------
   -- Record --
   ------------

   procedure Start_Record (NS, Name : String);
   --  Must be called when a new record named Name as been parsed

   procedure New_Component (NS, Comp_Name, Comp_Type : String);
   --  Must be called when a new component has been parsed. This component
   --  will be added into the current record definition created by
   --  Start_Record.

   -----------
   -- Array --
   -----------

   procedure Start_Array
     (NS, Name                     : String;
      Component_NS, Component_Type : String;
      Length                   : Natural := 0);
   --  Must be called when an array definition has been parsed

   -----------------
   -- Enumeration --
   -----------------

   procedure Start_Enumeration (NS, Name : String);
   --  Must be called when a new enumeration type named Name as been parsed

   procedure New_Literal (Name : String);
   --  Must be called for each enumeration value parsed

   -----------
   -- Types --
   -----------

   procedure Register_Derived
     (NS, Name : String;
      Def      : Type_Data);
   --  Register a derived type

   procedure Register_Type
     (NS, Name : String;
      Def      : Type_Data);
   --  Register a user defined type

   function Type_Exists (NS, Name : String) return Boolean;
   --  Returns True if Name exists in the type list

   -----------------
   -- Definitions --
   -----------------

   --  The definitions recorded by the routines above, to be used by the
   --  writers.

   type Parameter;
   type Parameter_Access is access Parameter;

   type Parameter is record
      Name      : Unbounded_String;
      Type_Name : Unbounded_String;
      XSD_Name  : Unbounded_String;
      Next      : Parameter_Access;
   end record;

   type Mode is (Routine, Structure, Table, Simple_Type, Enumeration);

   type Definition (Def_Mode : Mode := Routine) is record
      Name       : Unbounded_String;
      NS         : Unbounded_String;
      Parameters : Parameter_Access;
      --  The formal parameters of a routine, the components of a structure,
      --  the literals of an enumeration, a single item describing the
      --  component of a table or the parent of a simple type.
      Last       : Parameter_Access;

      case Def_Mode is
         when Routine =>
            Return_Type   : Parameter_Access;
            Documentation : Unbounded_String;
            Route         : Unbounded_String;
            Location      : Unbounded_String;

         when Table =>
            Length : Natural;

         when Simple_Type =>
            Min, Max : Unbounded_String;
            Len      : Unbounded_String;

         when Structure | Enumeration =>
            null;
      end case;
   end record;

   package Profiles is new Ada.Containers.Vectors (Positive, Definition);

   function List return not null access constant Profiles.Vector;
   --  Returns all definitions found for the current API

   function Has_Types return Boolean;
   --  Returns True if at least one type has been registered

   -----------------
   -- Name-spaces --
   -----------------

   --  Each name-space is named n<N> where <N> is a number starting at 1 and
   --  incrementing. The map keeps the relation between the name-space value
   --  (string http://.../) and the actual number.

   package NS_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (String, Positive, Ada.Strings.Hash, "=", "=");

   function Name_Spaces return not null access constant NS_Maps.Map;
   --  Returns all name-spaces referenced by the definitions

   procedure Insert_NS (Value : String);
   --  Insert a new name-space value into the name-spaces table

   function NS_Prefix (Value : String) return String;
   --  Returns the name-space prefix for the given name-space value

   function NS_Value (Prefix : String) return String;
   --  Returns the name-space value for the given name-space prefix, or the
   --  empty string if not found.

end Ada2WSDL.Definitions;
