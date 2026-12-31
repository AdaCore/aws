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

--  Write the OpenAPI document for the definitions recorded by the parser

package Ada2OpenAPI.Writer is

   procedure Write (Filename, Server, API_Version : String);
   --  Write out the OpenAPI document into Filename. Each routine is an
   --  operation with the route POST /<service>/<routine>. Server is the URL
   --  of the server, not written if empty, the default is then "/" (OAS
   --  4.8.1). API_Version is the version of the API described by the document
   --  (OAS 4.8.2), not to be confused with the version of the specification.

end Ada2OpenAPI.Writer;
