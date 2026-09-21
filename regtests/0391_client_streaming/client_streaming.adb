------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                       Copyright (C) 2026, AdaCore                        --
--                                                                          --
--  This is free software;  you can redistribute it  and/or modify it       --
--  under terms of the  GNU General Public License as published  by the     --
--  Free Software  Foundation;  either version 3,  or (at your option) any  --
--  later version.  This software is distributed in the hope  that it will  --
--  be useful, but WITHOUT ANY WARRANTY; without even the implied warranty --
--  of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU     --
--  General Public License for more details.                               --
--                                                                          --
--  You should have  received  a copy of the GNU General  Public  License   --
--  with this program;  if not, go  to http://www.gnu.org/licenses for a  complete copy  --
--  of the license.                                                         --
------------------------------------------------------------------------------

--  Test that a response body is left unread on the socket when the client
--  connection is in streaming mode. This is the contract used by the client
--  API (Read, Read_Some) and by SOAP.Client.Call in HTTP/1.
--
--  A non successful answer is an exception, in that case the body is read
--  explicitly by SOAP.Client to report the server error message.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Client;
with AWS.Messages;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;

with SOAP.Client;
with SOAP.Message.Payload;
with SOAP.Message.Response;
with SOAP.Message.XML;
with SOAP.Parameters;
with SOAP.Types;

procedure Client_Streaming is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use type Stream_Element_Offset;

   HTTP : Server.HTTP;

   ----------------
   -- SOAP_Call --
   ----------------

   procedure SOAP_Call (URI : String; Label : String) is
      use SOAP.Types;
      use type SOAP.Parameters.List;

      X       : constant Integer := 2;
      Y       : constant Integer := 3;
      P_Set   : constant SOAP.Parameters.List := +I (X, "x") & I (Y, "y");
      Payload : constant SOAP.Message.Payload.Object :=
                  SOAP.Message.Payload.Build ("multProc", P_Set);
   begin
      declare
         R : constant SOAP.Message.Response.Object'Class :=
               SOAP.Client.Call
                 (AWS.Server.Status.Local_URL (HTTP) & URI, Payload, URI);
      begin
         if R.Is_Error then
            Put_Line
              (Label & " = "
               & SOAP.Parameters.Get
                   (SOAP.Message.Parameters (R), "faultstring"));

         else
            Put_Line
              (Label & " = "
               & Integer'Image
                   (SOAP.Parameters.Get
                      (SOAP.Message.Parameters (R), "result")));
         end if;
      end;
   exception
      when E : others =>
         Put_Line (Label & " raised " & Exceptions.Exception_Name (E));
   end SOAP_Call;

   -----------------
   -- Stream_Call --
   -----------------

   procedure Stream_Call is
      C    : Client.HTTP_Connection;
      R    : Response.Data;
      Data : Stream_Element_Array (1 .. 8_192);
      Last : Stream_Element_Offset;
   begin
      Client.Create
        (C, AWS.Server.Status.Local_URL (HTTP), Persistent => False);

      Client.Set_Streaming_Output (C, True);
      Client.Get (C, R, URI => "/plain");

      Client.Read (C, Data, Last);

      if Last < Data'First then
         Put_Line ("Stream body = <not read>");
      else
         Put_Line
           ("Stream body = "
            & Translator.To_String (Data (Data'First .. Last)));
      end if;

      Client.Close (C);
   exception
      when E : others =>
         Put_Line ("Stream body raised " & Exceptions.Exception_Name (E));
   end Stream_Call;

   -----------
   -- CB --
   -----------

   function CB (Request : Status.Data) return Response.Data;

   function SOAP_CB (Request : Status.Data) return Response.Data is
      use SOAP.Parameters;
      use SOAP.Types;

      P_Str      : aliased constant String := AWS.Status.Payload (Request);
      Payload    : constant SOAP.Message.Payload.Object :=
                     SOAP.Message.XML.Load_Payload (P_Str);
      Parameters : constant SOAP.Parameters.List :=
                     SOAP.Message.Parameters (Payload);
      Answer     : SOAP.Message.Response.Object;
   begin
      Answer := SOAP.Message.Response.From (Payload);

      SOAP.Message.Set_Parameters
        (Answer,
         +I (SOAP.Parameters.Get (Parameters, "x")
               + SOAP.Parameters.Get (Parameters, "y"), "result"));

      return SOAP.Message.Response.Build (Answer);
   end SOAP_CB;

   -----------
   -- CB --
   -----------

   function CB (Request : Status.Data) return Response.Data is
      SOAP_Action : constant String := AWS.Status.SOAPAction (Request);
   begin
      if SOAP_Action = "/error" then
         return Response.Build
           (Status_Code  => Messages.S413,
            Content_Type => MIME.Text_Plain,
            Message_Body => "Upload rejected");

      elsif SOAP_Action = "/soap_demo" then
         return SOAP_CB (Request);

      else
         return Response.Build (MIME.Text_HTML, "plain body");
      end if;
   end CB;

begin
   Server.Start
     (HTTP, "client_streaming", CB'Unrestricted_Access,
      Host => "localhost", Port => 0, Max_Connection => 5);

   --  A successful answer is parsed by SOAP.Message.XML which reads the
   --  message body from the connection (streaming mode).

   SOAP_Call ("/soap_demo", "SOAP result");

   --  For an error answer the body is not read by the caller, SOAP.Client
   --  reads it from the connection to report the server message.

   SOAP_Call ("/error", "SOAP error");

   Stream_Call;

   Server.Shutdown (HTTP);
end Client_Streaming;
