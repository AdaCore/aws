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

--  The server of the exchange office: the REST service generated from the
--  package Exchange, its OpenAPI document and a Web page to use it.

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Parameters;
with AWS.Response.Problem;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

with Exchange;
with Exchange_REST.CB;
with Exchange_Web;

procedure Exchange_Server is

   use Ada;
   use AWS;

   function Document
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data;
   --  Return the OpenAPI document of the service

   function Error
     (Request : Status.Data;
      E       : Exceptions.Exception_Occurrence) return Response.Data;
   --  Return the status for the exceptions of the package Exchange

   --------------
   -- Document --
   --------------

   function Document
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data
   is
      pragma Unreferenced (Request, Path);
   begin
      return Response.File
        (MIME.Application_JSON, "generated/exchange.json");
   end Document;

   -----------
   -- Error --
   -----------

   function Error
     (Request : Status.Data;
      E       : Exceptions.Exception_Occurrence) return Response.Data
   is
      pragma Unreferenced (Request);

      use type Exceptions.Exception_Id;

      Id      : constant Exceptions.Exception_Id :=
                  Exceptions.Exception_Identity (E);
      Message : constant String := Exceptions.Exception_Message (E);
   begin
      if Id = Exchange.Unknown_Order'Identity then
         return Response.Problem.Build (Messages.S404, Message);

      elsif Id = Exchange.Amount_Error'Identity then
         return Response.Problem.Build (Messages.S422, Message);

      else
         --  Let the dispatcher log the exception and return an error 500

         return Response.Empty;
      end if;
   end Error;

   WS   : Server.HTTP;
   Conf : Config.Object;
   H    : Exchange_REST.CB.Handler;

begin
   Config.Set.Server_Name (Conf, "Exchange office");
   Config.Set.Server_Host (Conf, "localhost");
   Config.Set.Server_Port (Conf, 8080);

   Exchange_REST.CB.Register (H);
   Exchange_Web.Register (H);

   H.Register ("GET", "/openapi.json", Document'Unrestricted_Access);
   H.Set_Exception_Handler (Error'Unrestricted_Access);

   Server.Start (WS, H, Conf);

   Text_IO.Put_Line
     ("Open http://localhost:" & Utils.Image (Server.Status.Port (WS))
      & " with a Web browser, press Q to stop the server.");

   Server.Wait (Server.Q_Key_Pressed);

   Server.Shutdown (WS);
end Exchange_Server;
