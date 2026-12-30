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

--  Test the document style WSDL of ada2wsdl when the name of the service is
--  not the one of the package.

with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Message.Payload;

with Shop.Orders_Service.Client;
with Shop.Orders_Service.Server;
with Shop.Orders_Service.Types;
with Store_Service.Client;
with Store_Service.Server;

procedure Doc_Service is

   use Ada.Text_IO;
   use AWS;
   use Shop.Orders_Service.Types;

   --  Implementation of the services

   function Discount
     (O : N1_Order_Type; Value : Integer) return N1_Order_Type is
     ((O with delta Price => O.Price - Value));

   function Total (O : N1_Order_Type) return Integer is
     (O.Quantity * O.Price);

   function Orders_Discount_CB is
     new Shop.Orders_Service.Server.Discount_CB (Discount);
   function Orders_Total_CB is
     new Shop.Orders_Service.Server.Total_CB (Total);
   function Store_Discount_CB is
     new Store_Service.Server.Discount_CB (Discount);
   function Store_Total_CB is
     new Store_Service.Server.Total_CB (Total);

   function HTTP_CB (Request : Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "HTTP"));

   function Orders_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (if SOAPAction = "Total"
      then Orders_Total_CB (SOAPAction, Payload, Request)
      else Orders_Discount_CB (SOAPAction, Payload, Request));

   function Store_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (if SOAPAction = "Total"
      then Store_Total_CB (SOAPAction, Payload, Request)
      else Store_Discount_CB (SOAPAction, Payload, Request));

   Orders_WS : Server.HTTP;
   Store_WS  : Server.HTTP;
   CNF       : Config.Object;
   O         : constant N1_Order_Type := (Quantity => 3, Price => 10);

begin
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);

   Server.Start
     (Orders_WS,
      SOAP.Dispatchers.Callback.Create
        (HTTP_CB'Unrestricted_Access,
         Orders_CB'Unrestricted_Access,
         Shop.Orders_Service.Schema),
      CNF);

   Server.Start
     (Store_WS,
      SOAP.Dispatchers.Callback.Create
        (HTTP_CB'Unrestricted_Access,
         Store_CB'Unrestricted_Access,
         Store_Service.Schema),
      CNF);

   declare
      package Client renames Shop.Orders_Service.Client;
      URL : constant String := Server.Status.Local_URL (Orders_WS);
   begin
      Put_Line ("total" & Client.Total (O, URL)'Image);
      Put_Line ("price" & Client.Discount (O, 2, URL).Price'Image);
   end;

   declare
      package Client renames Store_Service.Client;
      URL : constant String := Server.Status.Local_URL (Store_WS);
   begin
      Put_Line ("total" & Client.Total (O, URL)'Image);
      Put_Line ("price" & Client.Discount (O, 4, URL).Price'Image);
   end;

   Server.Shutdown (Orders_WS);
   Server.Shutdown (Store_WS);
end Doc_Service;
