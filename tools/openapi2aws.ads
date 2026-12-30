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

--  Generate the Ada code of a REST service from an OpenAPI document. The code
--  generator is the one of wsdl2aws.
--
--  The documents conforming to the OpenAPI Specification 3.1 are supported,
--  see https://spec.openapis.org/oas/v3.1.0.html. The references "OAS x.y.z"
--  in the comments are the sections of this specification.

package OpenAPI2AWS with Pure is

   Version : constant String := "1.0";

end OpenAPI2AWS;
