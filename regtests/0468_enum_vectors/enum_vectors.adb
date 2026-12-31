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

pragma Ada_2022;

--  Test the vectors of enumerations in SOAP messages, RPC/encoded, RPC/literal
--  and document/literal, and the items of an array without type attribute.

with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Message.Payload;
with SOAP.Message.XML;
with SOAP.Parameters;
with SOAP.Types;
with SOAP.WSDL.Schema;

with Encoded_Service.Client;
with Encoded_Service.Server;
with Encoded_Service.Types;
with Literal_Service.Client;
with Literal_Service.Server;
with Paint_Service.Client;
with Paint_Service.Server;
with Paint_Service.Types;

procedure Enum_Vectors is

   use Ada.Text_IO;
   use AWS;
   use Encoded_Service.Types;

   use all type N1_Color_Type;

   function HTTP_CB (Request : Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "HTTP"));

   --  Implementation of the service

   function Reverse_Order (List : N1_Colors_Type) return N1_Colors_Type;

   function Rotate
     (P : N1_Picture_Type; Others_P : N1_Pictures_Type)
      return N1_Picture_Type
   is
     (Id      => P.Id + Integer (Others_P.Length),
      Main    => Others_P.Last_Element.Main,
      Palette => Others_P.Last_Element.Palette);

   -------------------
   -- Reverse_Order --
   -------------------

   function Reverse_Order (List : N1_Colors_Type) return N1_Colors_Type is
      Result : N1_Colors_Type := List;
   begin
      Result.Reverse_Elements;
      return Result;
   end Reverse_Order;

   function Encoded_Reverse_Order is
     new Encoded_Service.Server.Reverse_Order_CB (Reverse_Order);
   function Encoded_Rotate is
     new Encoded_Service.Server.Rotate_CB (Rotate);
   function Literal_Reverse_Order is
     new Literal_Service.Server.Reverse_Order_CB (Reverse_Order);
   function Literal_Rotate is
     new Literal_Service.Server.Rotate_CB (Rotate);

   function Encoded_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (if SOAPAction = "Rotate"
      then Encoded_Rotate (SOAPAction, Payload, Request)
      else Encoded_Reverse_Order (SOAPAction, Payload, Request));

   function Literal_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (if SOAPAction = "Rotate"
      then Literal_Rotate (SOAPAction, Payload, Request)
      else Literal_Reverse_Order (SOAPAction, Payload, Request));

   generic
      Name   : String;
      Schema : SOAP.WSDL.Schema.Definition;
      SOAP_CB : SOAP.Dispatchers.SOAP_Callback;
      with function Call_Reverse
        (List : N1_Colors_Type; Endpoint : String) return N1_Colors_Type;
      with function Call_Rotate
        (P        : N1_Picture_Type;
         Others_P : N1_Pictures_Type;
         Endpoint : String) return N1_Picture_Type;
   procedure Test;
   --  Start a server and call the service

   procedure Test_Document;
   --  Likewise for the document/literal service, it has its own types

   procedure Load (Item_Type, Attribute, V1, V2 : String);
   --  Load a message with an array of Item_Type, the items have the given
   --  attribute.

   procedure Put (Name : String; List : N1_Colors_Type);
   --  Output all colors in List

   ----------
   -- Load --
   ----------

   procedure Load (Item_Type, Attribute, V1, V2 : String) is
      XML     : aliased String :=
                  "<?xml version='1.0' encoding='UTF-8'?>"
                  & "<soapenv:Envelope"
                  & " xmlns:soapenc="
                  & """http://schemas.xmlsoap.org/soap/encoding/"""
                  & " xmlns:soapenv="
                  & """http://schemas.xmlsoap.org/soap/envelope/"""
                  & " xmlns:n1=""http://soapaws/Paint_pkg/"""
                  & " xmlns:xsd=""http://www.w3.org/2001/XMLSchema"""
                  & " xmlns:xsi="
                  & """http://www.w3.org/2001/XMLSchema-instance"">"
                  & "<soapenv:Body><Call>"
                  & "<List soapenc:arrayType=""" & Item_Type & "[2]"""
                  & " xsi:type=""soapenc:Array"">"
                  & "<x" & Attribute & ">" & V1 & "</x>"
                  & "<x" & Attribute & ">" & V2 & "</x>"
                  & "</List></Call></soapenv:Body></soapenv:Envelope>";
      Payload : constant SOAP.Message.Payload.Object :=
                  SOAP.Message.XML.Load_Payload
                    (XML, Schema => Encoded_Service.Schema);
      List    : constant SOAP.Types.SOAP_Array :=
                  SOAP.Parameters.Get
                    (SOAP.Message.Parameters (Payload), "List");
   begin
      Put (Item_Type & Attribute & " :");

      for E of SOAP.Types.V (List) loop
         Put (' ' & SOAP.Types.XML_Type (E) & '=' & SOAP.Types.Image (E));
      end loop;

      New_Line;
   end Load;

   ---------
   -- Put --
   ---------

   procedure Put (Name : String; List : N1_Colors_Type) is
   begin
      Put (Name & " :");

      for C of List loop
         Put (' ' & C'Image);
      end loop;

      New_Line;
   end Put;

   ----------
   -- Test --
   ----------

   procedure Test is
      WS  : Server.HTTP;
      CNF : Config.Object;
   begin
      Put_Line ("== " & Name);

      Config.Set.Server_Host (CNF, "localhost");
      Config.Set.Server_Port (CNF, 0);

      Server.Start
        (WS,
         SOAP.Dispatchers.Callback.Create
           (HTTP_CB'Unrestricted_Access,
            SOAP_CB,
            Schema),
         CNF);

      declare
         URL : constant String := Server.Status.Local_URL (WS);
         R   : N1_Picture_Type;
      begin
         Put ("reverse", Call_Reverse ([], URL));
         Put ("reverse", Call_Reverse ([Red], URL));
         Put ("reverse", Call_Reverse ([Red, Green, Blue], URL));

         R := Call_Rotate
           ((Id => 1, Main => Red, Palette => [Red]),
            [(Id => 2, Main => Blue, Palette => []),
             (Id => 3, Main => Green, Palette => [Blue, Red])],
            URL);

         Put ("rotate" & R.Id'Image & ' ' & R.Main'Image, R.Palette);
      end;

      Server.Shutdown (WS);
   end Test;

   -------------------
   -- Test_Document --
   -------------------

   procedure Test_Document is

      subtype Colors is Paint_Service.Types.N1_Colors_Type;
      subtype Picture is Paint_Service.Types.N1_Picture_Type;
      subtype Pictures is Paint_Service.Types.N1_Pictures_Type;
      subtype Reverse_Result is Paint_Service.Types.Reverse_Order_Result;

      use all type Paint_Service.Types.N1_Color_Type;

      function Reverse_Order (List : Colors) return Reverse_Result;

      function Rotate (P : Picture; Others_P : Pictures) return Picture is
        (Id      => P.Id + Integer (Others_P.Length),
         Main    => Others_P.Last_Element.Main,
         Palette => Others_P.Last_Element.Palette);

      procedure Put (Name : String; List : Colors);
      --  Output all colors in List

      ---------
      -- Put --
      ---------

      procedure Put (Name : String; List : Colors) is
      begin
         Put (Name & " :");

         for C of List loop
            Put (' ' & C'Image);
         end loop;

         New_Line;
      end Put;

      -------------------
      -- Reverse_Order --
      -------------------

      function Reverse_Order (List : Colors) return Reverse_Result is
         Result : Colors := List;
      begin
         Result.Reverse_Elements;
         return (Reverse_Order_Result => Result);
      end Reverse_Order;

      function Reverse_Order_CB is
        new Paint_Service.Server.Reverse_Order_CB (Reverse_Order);
      function Rotate_CB is
        new Paint_Service.Server.Rotate_CB (Rotate);

      function SOAP_CB
        (SOAPAction : String;
         Payload    : SOAP.Message.Payload.Object;
         Request    : Status.Data) return Response.Data is
        (if SOAPAction = "Rotate"
         then Rotate_CB (SOAPAction, Payload, Request)
         else Reverse_Order_CB (SOAPAction, Payload, Request));

      WS  : Server.HTTP;
      CNF : Config.Object;

   begin
      Put_Line ("== document/literal");

      Config.Set.Server_Host (CNF, "localhost");
      Config.Set.Server_Port (CNF, 0);

      Server.Start
        (WS,
         SOAP.Dispatchers.Callback.Create
           (HTTP_CB'Unrestricted_Access,
            SOAP_CB'Unrestricted_Access,
            Paint_Service.Schema),
         CNF);

      declare
         package Client renames Paint_Service.Client;

         URL : constant String := Server.Status.Local_URL (WS);
         R   : Picture;
      begin
         Put ("reverse", Client.Reverse_Order ([], URL).Reverse_Order_Result);
         Put
           ("reverse", Client.Reverse_Order ([Red], URL).Reverse_Order_Result);
         Put
           ("reverse",
            Client.Reverse_Order ([Red, Green, Blue], URL)
              .Reverse_Order_Result);

         R := Client.Rotate
           ((Id => 1, Main => Red, Palette => [Red]),
            [(Id => 2, Main => Blue, Palette => []),
             (Id => 3, Main => Green, Palette => [Blue, Red])],
            URL);

         Put ("rotate" & R.Id'Image & ' ' & R.Main'Image, R.Palette);
      end;

      Server.Shutdown (WS);
   end Test_Document;

   function Encoded_Call_Reverse
     (List : N1_Colors_Type; Endpoint : String) return N1_Colors_Type is
     (Encoded_Service.Client.Reverse_Order (List, Endpoint));

   function Encoded_Call_Rotate
     (P        : N1_Picture_Type;
      Others_P : N1_Pictures_Type;
      Endpoint : String) return N1_Picture_Type is
     (Encoded_Service.Client.Rotate (P, Others_P, Endpoint));

   function Literal_Call_Reverse
     (List : N1_Colors_Type; Endpoint : String) return N1_Colors_Type is
     (Literal_Service.Client.Reverse_Order (List, Endpoint));

   function Literal_Call_Rotate
     (P        : N1_Picture_Type;
      Others_P : N1_Pictures_Type;
      Endpoint : String) return N1_Picture_Type is
     (Literal_Service.Client.Rotate (P, Others_P, Endpoint));

   procedure Test_Encoded is new Test
     ("rpc/encoded", Encoded_Service.Schema, Encoded_CB'Unrestricted_Access,
      Encoded_Call_Reverse, Encoded_Call_Rotate);

   procedure Test_Literal is new Test
     ("rpc/literal", Literal_Service.Schema, Literal_CB'Unrestricted_Access,
      Literal_Call_Reverse, Literal_Call_Rotate);

begin
   Test_Encoded;
   Test_Literal;
   Test_Document;

   Put_Line ("== items");

   Load ("n1:Color", "", "Red", "Blue");
   Load ("n1:Color", " type=""n1:Color""", "Red", "Blue");
   Load ("n1:Color", " xsi:type=""n1:Color""", "Red", "Blue");
   Load ("xsd:int", "", "1", "2");
   Load ("xsd:int", " xsi:type=""xsd:int""", "1", "2");
   Load ("xsd:string", "", "a", "b");
end Enum_Vectors;
