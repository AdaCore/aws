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

--  Dispatch a specific request to a callback depending on the request method
--  and on the path, whose variable parts are passed to the callback. This is
--  to be used for example to implement REST services.
--
--  All the errors are answered with a problem details object in JSON, see
--  AWS.Response.Problem:
--
--     400 : the callback has raised Bad_Request
--     404 : the path is not known and there is no default callback
--     405 : the path is known but not for this method, the header Allow has
--           the list of supported methods (RFC 9110, 15.5.6)
--     413 : the body has not been uploaded as it is above Upload_Size_Limit.
--           If the length of the body is not known in advance this error is
--           sent by the server itself, in plain text.
--     415 : the media type of the body is not the one of the route
--     500 : the callback has raised another exception
--     501 : the method is not a standard one and is not used by any route
--           (RFC 9110, 9.1)
--
--  The paths are the ones used in an OpenAPI document. The sections 3.2 (Path
--  Templating) and 4.8.8 (Paths Object) of the OpenAPI Specification 3.1.0 are
--  followed, see https://spec.openapis.org/oas/v3.1.0.html.

with Ada.Exceptions;

with AWS.Dispatchers;
with AWS.Parameters;
with AWS.Response;
with AWS.Status;

private with Ada.Containers.Indefinite_Ordered_Maps;
private with Ada.Containers.Vectors;
private with Ada.Strings.Unbounded;

package AWS.Services.Dispatchers.Route is

   type Handler is new AWS.Dispatchers.Handler with private;

   Route_Error : exception;
   --  Raised by the routines below for a wrong route

   Bad_Request : exception;
   --  To be raised by a callback if the request is not valid. The exception
   --  message is sent to the client.

   type Callback is access function
     (Request : Status.Data;
      Path    : AWS.Parameters.List) return Response.Data;
   --  Path has the values found in the path, decoded, under the names given
   --  when registering the route. A value is never empty, "." or "..", but it
   --  can contain any character, including a slash.

   procedure Register
     (Dispatcher : in out Handler;
      Method     : String;
      Path       : String;
      Action     : Callback;
      Body_Type  : String := "");
   --  Register the callback for a method and a path.
   --
   --  Method is case sensitive. If there is a callback for GET it is also used
   --  for HEAD, unless there is one for HEAD.
   --
   --  Path starts with a slash. A segment, the part between two slashes, is
   --  either a constant or a name in curly brackets which matches any value:
   --
   --     /orders/{id}/lines/{line}
   --
   --  The constants are not encoded. If different paths are matching a
   --  request, the one with a constant is used rather than the one with a
   --  name, starting with the leftmost segment. The method is looked up after
   --  that, so in this path only. The OpenAPI Specification, 4.8.8, requires
   --  the constant paths to be matched first and leaves the other cases to the
   --  implementation.
   --
   --  Body_Type is the media type which must be used for the body of the
   --  request, there is no check if it is empty.
   --
   --  Raises Route_Error if Path or Method is not valid, if there is already a
   --  callback for this route or if the same path has already been registered
   --  with other names (such paths are identical and so invalid, OpenAPI
   --  Specification, 4.8.8).

   procedure Unregister
     (Dispatcher : in out Handler;
      Method     : String;
      Path       : String);
   --  Removes the callback for this route. Method and Path must have exactly
   --  the values used with Register, raises Route_Error otherwise.

   procedure Register_Default_Callback
     (Dispatcher : in out Handler;
      Action     : AWS.Dispatchers.Handler'Class);
   --  Register the default callback. This will be used if no path matches the
   --  request.

   type Exception_Handler is access function
     (Request : Status.Data;
      Error   : Ada.Exceptions.Exception_Occurrence) return Response.Data;
   --  Returns the answer for an exception, or Response.Empty for an exception
   --  which is not handled.

   procedure Set_Exception_Handler
     (Dispatcher : in out Handler;
      Action     : Exception_Handler);
   --  Set the routine called when a callback raises an exception other than
   --  Bad_Request. This is a way to have a specific status for some exceptions
   --  of the application. If the exception is not handled, it is written into
   --  the error log of the server and the client receives an error 500 without
   --  any information about the exception. In any case the exception does not
   --  reach the server, so its unexpected exception handler is not called.

private

   use Ada.Strings.Unbounded;

   overriding procedure Finalize (Dispatcher : in out Handler);

   overriding function Dispatch
     (Dispatcher : Handler;
      Request    : Status.Data) return Response.Data;

   overriding function Clone (Dispatcher : Handler) return Handler;
   --  Returns a deep copy of the dispatcher

   type Segment is record
      Is_Name : Boolean;
      Value   : Unbounded_String;
      --  The name or the constant
   end record;

   package Segment_Vectors is
     new Ada.Containers.Vectors (Positive, Segment);

   type Method_Action is record
      Action    : Callback;
      Body_Type : Unbounded_String;
   end record;

   package Method_Maps is
     new Ada.Containers.Indefinite_Ordered_Maps (String, Method_Action);

   type Path_Data is record
      Path     : Unbounded_String;
      Segments : Segment_Vectors.Vector;
      Methods  : Method_Maps.Map;
      --  Never empty
   end record;

   package Path_Vectors is
     new Ada.Containers.Vectors (Positive, Path_Data);

   type Handler is new AWS.Dispatchers.Handler with record
      Action   : AWS.Dispatchers.Handler_Class_Access;
      On_Error : Exception_Handler;
      Table    : Path_Vectors.Vector;
   end record;

end AWS.Services.Dispatchers.Route;
