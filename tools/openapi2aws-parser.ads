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

--  Parse an OpenAPI document and call the code generator for each operation

with WSDL2AWS.Generator;

package OpenAPI2AWS.Parser is

   OpenAPI_Error : exception;
   --  Raised if the document is not valid or has an unsupported construct

   procedure Parse
     (O        : in out WSDL2AWS.Generator.Object;
      Filename : String;
      Service  : String;
      Endpoint : String;
      Ada_Spec : Boolean;
      Skip     : Boolean;
      Quiet    : Boolean);
   --  Generate the service described by the document. Service is the name of
   --  the service, the default is the title of the document. Endpoint is the
   --  URL of the server, the default is the first server of the document.
   --  Ada_Spec must be True if the types are coming from an Ada spec, the
   --  constraints are then checked by these types.
   --
   --  If Skip is True the operations which are not supported are ignored, with
   --  a warning, instead of raising OpenAPI_Error.
   --
   --  The versions 3.0 and 3.1 of the specification are supported. The main
   --  restrictions are:
   --
   --     - The parameters are in the path, the query or the body, which must
   --       be a JSON value.
   --
   --     - There is no equivalent for anyOf and oneOf, unless there is a
   --       single schema and null, nor for the recursive schemas and the maps.
   --
   --     - An optional or nullable value is a vector with at most one item.

end OpenAPI2AWS.Parser;
