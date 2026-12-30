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
`OpenAPI Specification <https://spec.openapis.org/oas/v3.1.0.html>`_.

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

* The path of an operation is `/<service>/<routine>`, the method is always
  `POST`. The name of the service is the name of the package, with a dash
  instead of the dots, unless option *-s* is used.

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
