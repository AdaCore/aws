------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                       Copyright (C) 2026, AdaCore                        --
--                                                                          --
--  This library is free software;  you can redistribute it and/or modify   --
--  it under terms of the  GNU General Public License  as published by the  --
--  Free Software  Foundation;  either version 3,  or (at your  option) any --
--  later version. This library is distributed in the hope that it will be  --
--  useful, but WITHOUT ANY WARRANTY;  without even the implied warranty of --
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                    --
--                                                                          --
--  As a special exception under Section 7 of GPL version 3, you are        --
--  granted additional permissions described in the GCC Runtime Library     --
--  Exception, version 3.1, as published by the Free Software Foundation.   --
--                                                                          --
--  You should have received a copy of the GNU General Public License and   --
--  a copy of the GCC Runtime Library Exception along with this program;    --
--  see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see   --
--  <http://www.gnu.org/licenses/>.                                         --
--                                                                          --
--  As a special exception, if other files instantiate generics from this   --
--  unit, or you link this unit with other files to produce an executable,  --
--  this  unit  does not  by itself cause  the resulting executable to be   --
--  covered by the GNU General Public License. This exception does not      --
--  however invalidate any other reasons why the executable file  might be  --
--  covered by the  GNU Public License.                                     --
------------------------------------------------------------------------------

pragma Ada_2022;

--  Error messages in JSON as described in RFC 9457 (Problem Details for HTTP
--  APIs). This is to be used for a client which is a program, for which the
--  HTML messages of AWS.Response.Acknowledge are of no use.

package AWS.Response.Problem is

   function Build
     (Status_Code : Messages.Status_Code;
      Detail      : String := "";
      Title       : String := "";
      Type_URI    : String := "";
      Instance    : String := "") return Data
   with Post => not Is_Empty (Build'Result)
                and then Response.Status_Code (Build'Result) = Status_Code;
   --  Returns a message whose body is a problem details object, the media type
   --  is AWS.MIME.Application_Problem_JSON. The members are:
   --
   --     Detail   : explanation specific to this occurrence of the problem. It
   --                is sent to the client, so it should not contain internal
   --                information.
   --
   --     Title    : summary of the type of problem. The default is the reason
   --                phrase of Status_Code.
   --
   --     Type_URI : a URI which identifies the type of problem. If not set
   --                there is no more information than Status_Code.
   --
   --     Instance : a URI which identifies this occurrence of the problem.
   --
   --  The optional members are not sent if they are empty. The strings are
   --  expected to be encoded in UTF-8, if this is not the case they are taken
   --  as Latin-1.

end AWS.Response.Problem;
