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

--  Test xsd:anyURI in a record and in an array, and with characters having a
--  special meaning in XML.

with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Message.Payload;
with SOAP.Types;

with Pages;
with Pages_Service.CB;
with Pages_Service.Client;
with Site_Service.Client;
with Site_Service.Server;
with Site_Service.Types;

procedure Any_URI is

   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   URL : constant String := "http://localhost/a?b=1&c=%20";

   function Echo
     (Item : Site_Service.Types.n1_Page_Type;
      Base : Site_Service.Types.n1_Base_Type)
      return Site_Service.Types.Echo_Result;
   --  Return Item with Base added

   function HTTP_CB (Request : Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "HTTP"));

   function Site_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data;

   ----------
   -- Echo --
   ----------

   function Echo
     (Item : Site_Service.Types.n1_Page_Type;
      Base : Site_Service.Types.n1_Base_Type)
      return Site_Service.Types.Echo_Result is
   begin
      return Result : Site_Service.Types.Echo_Result := Item do
         Result.See.Append (Site_Service.Types.To_Unbounded_String (Base));
      end return;
   end Echo;

   function Echo_CB is new Site_Service.Server.Echo_CB (Echo);

   -------------
   -- Site_CB --
   -------------

   function Site_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (Echo_CB (SOAPAction, Payload, Request));

   CNF : Config.Object;

begin
   --  All the text types must be escaped (XML 1.0, 2.4)

   Put_Line (SOAP.Types.XML_Image (SOAP.Types.S ("<&>", "S")));
   Put_Line (SOAP.Types.XML_Image (SOAP.Types.NS ("<&>", "NS")));
   Put_Line (SOAP.Types.XML_Image (SOAP.Types.T ("<&>", "T")));
   Put_Line
     (SOAP.Types.XML_Image
        (SOAP.Types.AnyURI ("http://host/?a=1&b='2'", "U", "xsd:anyURI")));

   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);

   declare
      WS   : Server.HTTP;
      Page : Pages.Page :=
               (Name   => To_Unbounded_String ("home"),
                Where  => To_Unbounded_String (URL),
                others => <>);
   begin
      Page.See.Append (To_Unbounded_String ("urn:a"));

      Server.Start
        (WS,
         SOAP.Dispatchers.Callback.Create
           (HTTP_CB'Unrestricted_Access,
            Pages_Service.CB.SOAP_CB'Access,
            Pages_Service.Schema),
         CNF);

      declare
         R : constant Pages.Page :=
               Pages_Service.Client.Echo
                 (Item     => Page,
                  Base     => "urn:b",
                  Endpoint => Server.Status.Local_URL (WS));
      begin
         Put_Line (To_String (R.Name) & ' ' & To_String (R.Where));

         for L of R.See loop
            Put_Line ("  " & To_String (L));
         end loop;
      end;

      Server.Shutdown (WS);
   end;

   declare
      WS   : Server.HTTP;
      Page : Site_Service.Types.n1_Page_Type :=
               (Name   => To_Unbounded_String ("site"),
                Where  => Site_Service.Types.To_n1_Address_Type
                            (To_Unbounded_String (URL)),
                others => <>);
   begin
      Page.See.Append (To_Unbounded_String ("urn:a"));

      Server.Start
        (WS,
         SOAP.Dispatchers.Callback.Create
           (HTTP_CB'Unrestricted_Access,
            Site_CB'Unrestricted_Access,
            Site_Service.Schema),
         CNF);

      declare
         R : constant Site_Service.Types.Echo_Result :=
               Site_Service.Client.Echo
                 (Item     => Page,
                  Base     => Site_Service.Types.From_String ("urn:b"),
                  Endpoint => Server.Status.Local_URL (WS));
      begin
         Put_Line (To_String (R.Name) & ' ' & To_String
                     (Site_Service.Types.To_Unbounded_String (R.Where)));

         for L of R.See loop
            Put_Line ("  " & To_String (L));
         end loop;
      end;

      Server.Shutdown (WS);
   end;
end Any_URI;
