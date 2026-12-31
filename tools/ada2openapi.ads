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

--  Generate an OpenAPI document from an Ada spec. The spec is analysed by
--  Ada2WSDL.Parser, as done by ada2wsdl.
--
--  The document conforms to the OpenAPI Specification 3.1.0, see
--  https://spec.openapis.org/oas/v3.1.0.html. The references "OAS x.y.z" in
--  the comments are the sections of this specification.

package Ada2OpenAPI is

   Version : constant String := "1.0";

   OAS_Version : constant String := "3.1.0";
   --  The version of the OpenAPI Specification, OAS 4.1

   Parameter_Error : exception;
   --  Raised if ada2openapi received a wrong option/parameter

end Ada2OpenAPI;
