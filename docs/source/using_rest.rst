.. _Using_REST:

**********
Using REST
**********

.. index:: REST
.. index:: OpenAPI

A `REST` service exchanges `JSON` messages over `HTTP`. Such a service is
described by an `OpenAPI` document, which has the same role as a `WSDL`
document for `SOAP`: it contains the paths, the parameters, the results and
the types of the service. `AWS` uses the version 3.1 of the
`OpenAPI Specification <https://spec.openapis.org/oas/v3.1.0.html>`_, documents
with the version 3.0 can also be read.

.. _Creating_OpenAPI_documents:

Creating OpenAPI documents
==========================

.. index:: ada2openapi

`ada2openapi` creates an `OpenAPI` document from an Ada package spec. It
supports the same specs as `ada2wsdl`, see :ref:`Using_WSDL`, and is also based
on `LibAdaLang`.

.. _Using_ada2openapi:

Using ada2openapi
-----------------

.. highlight:: ada

Given the following Ada spec file::

 package Simple is

    type Percent is range 0 .. 100;

    function Plus (Value : Natural; Rate : Percent) return Natural;
    --  Add Rate to Value

 end Simple;

.. highlight:: sh

The document :file:`simple.json` is created with::

 $ ada2openapi simple.ads

.. highlight:: none

It contains the description of the operation, here without the part about the
errors::

 "/Simple/Plus": {
   "post": {
     "operationId": "Plus",
     "summary": "Add Rate to Value",
     "requestBody": {
       "required": true,
       "content": {
         "application/json": {
           "schema": {
             "type": "object",
             "required": [ "Value", "Rate" ],
             "properties": {
               "Value": { "type": "integer", "format": "int32", "minimum": 0 },
               "Rate": { "$ref": "#/components/schemas/Percent" }
             }
           }
         }
       }
     },
     "responses": {
       "200": {
         "description": "Success",
         "content": {
           "application/json": {
             "schema": { "type": "integer", "format": "int32", "minimum": 0 }
           }
         }
       }
     }
   }
 }

The rules are:

* The path of an operation is `/<service>/<routine>` and the method is `POST`,
  see :ref:`REST_annotation` to use other ones. The name of the service is the
  name of the package, with a dash instead of the dots, unless option *-s* is
  used.

* The body of the request is a `JSON` object with one property per parameter,
  all of them are required. There is no body if the routine has no parameter.

* The body of the response is the value returned by the function, with the
  status 200. For a procedure the status is 204 and there is no body.

* An error is described by a `Problem` object as defined in `RFC 9457`.

* The comment following the routine is used as documentation. The first
  sentence is the summary of the operation.

* The document has only the types used by the routines. When two of them have
  the same name, in different packages, the name is prefixed by the package
  name. This is also the case for a type named `Problem`.

.. _REST_annotation:

Choosing the method and the path
--------------------------------

.. highlight:: ada

The default route is enough to call a service. When the `URL` matters, to have
answers which can be cached or to follow an existing `API` for example, the
method and the path are given by an annotation::

 function Get (Id : Order_Id) return Order
   with Annotate => (AWS, REST, "GET /orders/{id}");

 function List (Status : State; Max : Positive) return Id_Set.Vector
   with Annotate => (AWS, REST, "GET /orders");

 procedure Update (Id : Order_Id; Item : Order)
   with Annotate => (AWS, REST, "PUT /orders/{id}");

`Annotate` is an aspect of `GNAT` for external tools, it has no effect on the
compiled code. It is ignored by `ada2wsdl`, so the same spec can be used for a
`SOAP` service.

The method is `GET`, `POST`, `PUT`, `PATCH` or `DELETE`. The parameters are:

* in the path for the ones whose name is in curly brackets, which must be a
  full segment of the path. The casing is ignored to find the parameter and the
  document has the name as written in the path.

* in the query for the other ones with `GET` and `DELETE`, as in
  `/orders?Status=Pending&Max=10`.

* in the body for the other ones with `POST`, `PUT` and `PATCH`. If there is
  only one and this is a record, the body is the record itself. Otherwise the
  body is an object with one property per parameter, as for the default route.

.. highlight:: none

For `Update` above the request is::

 PUT /orders/12
 {"Customer": "Ada", "Status": "Shipped"}

The name of the parameter, `Item`, is recorded in the document with the
extension `x-body-name`, for `openapi2aws`.

A record or an array can only be in the body. The routes must all be different,
and two paths which differ only by the names of the parameters are not
accepted.

.. _Ada_mapping_to_OpenAPI:

Ada mapping to OpenAPI
----------------------

*Integer*
  Mapped to **integer**, format **int32**. *Natural* and *Positive* have a
  minimum.

*SOAP.Types.Long*
  Mapped to **integer**, format **int64**.

*SOAP.Types.Short*, *SOAP.Types.Byte*, *SOAP.Types.Unsigned_...*
  Mapped to **integer** with a minimum and a maximum.

*SOAP.Types.Big_Integer*
  Mapped to **integer**.

*Float*, *Long_Float*
  Mapped to **number**, format **float** or **double**.

*SOAP.Types.Decimal*
  Mapped to **number**.

*Boolean*
  Mapped to **boolean**.

*String*, *Unbounded_String*
  Mapped to **string**.

*Character*
  Mapped to **string** with a length of 1.

*Ada.Calendar.Time*, *SOAP.Types.Local_Date*, *SOAP.Types.Local_Time*
  Mapped to **string**, format **date-time**, **date** or **time**.

*Duration*
  Mapped to **string**, format **duration**.

*SOAP.Utils.SOAP_Base64*
  Mapped to **string**, with **base64** as content encoding.

*Types with a range*
  Mapped to the corresponding type with a minimum and a maximum.

*Derived types*
  Mapped to a reference to the parent type, with the minimum and maximum if
  there is a range.

*Enumerations*
  Mapped to **string** with the list of the literals.

*Records*
  Mapped to **object**.

*Arrays*, *Ada.Containers.Vectors*
  Mapped to **array**.

Note that many clients read the numbers as floating point values, this is the
case in `JavaScript`. The integers above 2**53 lose some digits with such
clients.

.. _ada2openapi:

ada2openapi
-----------

::

 Usage: ada2openapi [options] ada_spec

`ada2openapi` options are:

*-a url*
  Specify the `URL` of the server. By default there is no server in the
  document, the paths are then relative to the server the document is
  downloaded from.

*-api-version ver*
  Specify the version of the service, the default value is 1.0.0.

*-f*
  Force creation of the document. Overwrite existing file with the same name.

*-noenum*
  Map the Ada enumerations to a string.

*-o file*
  Generate the document into file. The default is the name of the spec with
  the extension :file:`.json`.

*-P proj*
  The project file to use for the spec. It is needed if the spec uses types
  from other projects, `SOAP.Types` for example.

*-q*
  Quiet mode (no output)

*-s name*
  Specify the service name, by default the spec package's name is used.

*-v*
  Verbose mode, display the parsed spec.

.. _Generating_a_REST_server:

Generating a REST server and client
===================================

.. index:: openapi2aws

`openapi2aws` generates the code of a server and of a client from an `OpenAPI`
document. It shares its code generator with `wsdl2aws`, the types are the same
for a `SOAP` and for a `REST` service.

.. _Using_openapi2aws:

Using openapi2aws
-----------------

.. highlight:: sh

A server for the package `Simple` above is created with::

 $ ada2openapi simple.ads
 $ openapi2aws -cb -spec simple -main server simple.json

This generates, for the service `Simple`:

*Simple_REST*
  The root package.

*Simple_REST.Types*
  The types of the service and the conversion routines.

*Simple_REST.Server*
  A generic function for each operation. It reads the parameters, calls the
  formal routine and returns its result.

*Simple_REST.Client*
  The routines to call the service, see :ref:`REST_client`.

*Simple_REST.CB*
  The instances of the generic functions with the routines of the package
  `Simple`, and the routes.

*Server*
  The main procedure.

.. highlight:: ada

`Simple_REST.CB.Register` adds the routes into a dispatcher, see
`AWS.Services.Dispatchers.Route`. This dispatcher can have other routes, a
default callback, and a callback to map the exceptions of the service to an
`HTTP` status::

 H : AWS.Services.Dispatchers.Route.Handler;

 Simple_REST.CB.Register (H);

 AWS.Server.Start (WS, H, Conf);

.. highlight:: none

Then the service can be called with any `HTTP` client::

 $ curl -H "Content-Type: application/json" \
     -d '{"Value": 50, "Rate": 10}' http://localhost/Simple/Plus
 55

The errors are returned as a `Problem` object, `RFC 9457`:

*400*
  The body is not valid: this is not `JSON`, a parameter is missing, a value
  has the wrong type or is out of range. Unknown properties and unknown
  parameters in the query are ignored.

*404*, *405*
  There is no such path, or it does not support this method.

*415*
  The body is not of the type given in the document, :file:`application/json`
  most of the time.

*500*
  An exception has been raised by the routine of the user.

.. _REST_client:

Calling a REST service
----------------------

.. highlight:: ada

The package `Simple_REST.Client` has two routines for each operation. The first
one creates a connection for the call, its last parameters are the `URL` of the
server and the timeouts. The second one uses a connection created with
`AWS.Client.Create`, which can have a proxy, an authentication or use
`HTTP/2`::

 Result := Simple_REST.Client.Plus (50, 10);

 Result := Simple_REST.Client.Plus
   (50, 10, Endpoint => "http://localhost:8080");

 AWS.Client.Create (Connection, "http://localhost:8080", Persistent => True);
 Result := Simple_REST.Client.Plus (Connection, 50, 10);

The `URL` of a call is used to find the server only: the full path of the
operation, with the path of the server `URL`, is the one of the document.

The exception `REST_Error` is raised if the service returns an error. The
message has the status, the title and the detail of the `Problem` object. The
function `SOAP.Client.REST.Status_Code` returns the status, 400 and 408 are
also used by the client when the server cannot be reached or does not answer::

 exception
    when E : Simple_REST.Client.REST_Error =>
       if SOAP.Client.REST.Status_Code (E) = AWS.Messages.S404 then

`SOAP.Types.Data_Error` is raised if the result is not the one described in the
document, and if the value of a parameter in the path is empty, `"."` or
`".."`, as the request would be sent to another path.

.. highlight:: sh

A client does not need the Ada spec of the service, the types are created from
the document when options *-spec* and *-types* are not used::

 $ openapi2aws -noskel simple.json

.. _SOAP_and_REST:

SOAP and REST on the same server
--------------------------------

.. highlight:: sh

The same package can be used for a `SOAP` and a `REST` service. The units
generated by both tools have different names and can be in the same
directory::

 $ ada2wsdl -o simple.wsdl simple.ads
 $ wsdl2aws -cb -spec simple simple.wsdl
 $ ada2openapi simple.ads
 $ openapi2aws -cb -spec simple simple.json

.. highlight:: ada

`SOAP.Dispatchers.Callback` sends the requests having a `SOAPAction` to the
`SOAP` service and the other ones to the `REST` service::

 AWS.Server.Start
   (WS,
    SOAP.Dispatchers.Callback.Create
      (Simple_REST.CB.REST_CB'Access,
       Simple_Service.CB.SOAP_CB'Access,
       Simple_Service.Schema),
    Conf);

.. _Supported_OpenAPI_documents:

Supported OpenAPI documents
---------------------------

`openapi2aws` reads the `JSON` documents using the version 3.0 or 3.1 of the
specification. All the documents created by `ada2openapi` are supported, this
section is about the other ones.

.. highlight:: sh

An error is reported, with its location in the document, for a construct which
is not supported. With option *-skip* the operation using it is ignored, with a
warning, and the code is generated for the other ones::

 $ openapi2aws -skip -s Pets pets.json

A warning is also displayed for a constraint which is not checked by the
generated code.

.. highlight:: ada

*Names*
  The name of an operation is its `operationId`, or the method and the path if
  there is none. The characters which are not allowed in an Ada identifier are
  replaced by an underscore: `pet-id` is `pet_id`. A reserved word is prefixed
  by `v_`, a digit by `n`, and `+1` is `plus_1`. The names in the messages are
  the ones of the document. A name with a dot, a space or a non `ASCII`
  character is not supported.

*Types*
  The types are named after the ones in `components/schemas`. An object, an
  array or an enumeration described elsewhere is named after the operation or
  the type using it: `Pet_owner_Type` for the property `owner` of `Pet`.

*Optional values*
  A parameter or a property which is not required, or which can be null, is a
  vector with at most one item, as for `wsdl2aws`. It is not sent if the vector
  is empty::

   Pet.Tag := [];
   Pet.Tag := [To_Unbounded_String ("friendly")];

  An optional array is empty if it is missing.

*Parameters*
  They are in the path or in the query, where an array is a repeated parameter
  as in `?tag=a&tag=b`. A parameter in a header or in a cookie is ignored if it
  is optional, and not supported otherwise.

*Body*
  The body must be of type :file:`application/json`, or a type with the suffix
  :file:`+json`. If its schema is an object described in the operation there is
  one parameter for each property. Otherwise the body is a single parameter
  named by the extension `x-body-name`, or after the schema, or `Content`. In
  the first case the body is always required.

*Responses*
  The first successful response with a content is used, its status is the one
  returned by the server. The errors are always `Problem` objects.

*Combined schemas*
  The objects in `allOf` are merged. In `anyOf` and `oneOf` only a single schema
  with the type null is supported.

*Constraints*
  The minimum, maximum, lengths and pattern of a type in `components/schemas`
  are checked by the Ada type. The lengths and the pattern are predicates, so
  the generated code must be compiled with the assertions enabled. Patterns
  using repetition counts, character classes as `\\d` or assertions are not
  checked. The minimum and maximum of a parameter without named type are checked
  before calling the routine.

The following constructs are not supported: objects without properties and maps,
recursive schemas, arrays of arrays, alternatives between types, references to
other documents, forms and files.

Option *-cb* needs an Ada spec. When the types are created from the document,
the generic functions of the server must be instantiated and added to the
dispatcher with their method and path::

 function List_Pets_CB is new Pets_REST.Server.List_Pets_REST (List_Pets);

 H.Register ("GET", "/api/pets", List_Pets_CB'Access);

When option *-types* or *-spec* is used the types are the ones of the Ada spec.
As for `wsdl2aws` all of them must be in a single package, and the arrays must
be instances of `Ada.Containers.Vectors`.

.. _openapi2aws:

openapi2aws
-----------

::

 Usage: openapi2aws [options] <file>

The existing files with the same names are overwritten. `openapi2aws` options
are:

*-cb*
  Generate the callback, with the routes of the service. Options *-spec* or
  *-types* must be used.

*-d*
  Do not generate the date and time in the units.

*-e URL*
  Specify the `URL` of the server. By default this is the first server of the
  document or `http://localhost`. The path of this `URL` is added in front of
  all the paths.

*-http2*
  Use the `HTTP/2` protocol for the main procedure of the server.

*-main file*
  Generate the main procedure of the server, option *-cb* must be used.

*-noskel*
  Do not generate the server units. This cannot be used with option *-cb*.

*-nostub*
  Do not generate the client units.

*-q*
  Quiet mode (no output)

*-s name*
  Specify the service name, by default this is the title of the document.

*-skip*
  Ignore the operations which are not supported, with a warning, see
  :ref:`Supported_OpenAPI_documents`.

*-spec spec*
  Specify the name of the spec containing the routines, and the types if
  *-types* is not used.

*-types spec*
  Specify the name of the spec containing the types. If *-spec* is not used
  the routines are also taken from this spec.
