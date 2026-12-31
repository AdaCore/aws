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

--  Test the dispatcher based on the method and the path

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Dispatchers.Callback;
with AWS.Messages;
with AWS.MIME;
with AWS.Net;
with AWS.Parameters;
with AWS.Response.Problem;
with AWS.Server.Log;
with AWS.Server.Status;
with AWS.Services.Dispatchers.Route;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

procedure Dispatch_Route is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   package Route renames AWS.Services.Dispatchers.Route;

   Hook_Failure, Internal, Not_Found : exception;

   CRLF : constant String := ASCII.CR & ASCII.LF;
   JSON : constant String := "Content-Type: application/json" & CRLF;

   WS  : Server.HTTP;
   CNF : Config.Object;
   H   : Route.Handler;

   ---------------
   -- Callbacks --
   ---------------

   generic
      Name : String;
   function Answer_G
     (Request : Status.Data;
      Path    : AWS.Parameters.List) return Response.Data;
   --  Answer with the name of the callback and all the values

   function Default (Request : Status.Data) return Response.Data is
     (Response.Build
        (MIME.Text_Plain, "default " & Status.Encoded_Path (Request)));

   procedure Error_Log (Message : String);
   --  Callback for the error log

   function Get_Raise
     (Request : Status.Data;
      Path    : AWS.Parameters.List) return Response.Data;
   --  Raise the exception given in the path

   function On_Error
     (Request : Status.Data;
      Error   : Exceptions.Exception_Occurrence) return Response.Data;
   --  Exception hook

   -----------
   -- Tests --
   -----------

   procedure Call
     (Method, Target : String;
      Headers        : String := "";
      Content        : String := "");
   --  Send an HTTP/1.1 request as-is and output the answer

   procedure Output (R : Response.Data);
   --  Output the answer received by the AWS client

   procedure Test_Client (Version : HTTP_Protocol);
   --  Some requests with the AWS client

   procedure Test_Errors;

   procedure Test_Paths;

   procedure Test_Register;

   --------------
   -- Answer_G --
   --------------

   function Answer_G
     (Request : Status.Data;
      Path    : AWS.Parameters.List) return Response.Data
   is
      Result : Unbounded_String := To_Unbounded_String (Name);
   begin
      for K in 1 .. Path.Count loop
         declare
            Name  : constant String := Path.Get_Name (K);
            Value : constant String := Path.Get_Value (K);
         begin
            Append (Result, ' ' & Name & "=[" & Value & ']');
         end;
      end loop;

      if Status.Parameter (Request, "q") /= "" then
         Append (Result, " q=[" & Status.Parameter (Request, "q") & ']');
      end if;

      return Response.Build (MIME.Text_Plain, Result);
   end Answer_G;

   function Get_Item is new Answer_G ("Get_Item");
   function Get_Latest is new Answer_G ("Get_Latest");
   function Get_Latest_Line is new Answer_G ("Get_Latest_Line");
   function Get_Line is new Answer_G ("Get_Line");
   function Get_List is new Answer_G ("Get_List");
   function Head_Only is new Answer_G ("Head_Only");
   function Post is new Answer_G ("Post");
   function Remove is new Answer_G ("Remove");
   function Root is new Answer_G ("Root");
   function Update is new Answer_G ("Update");

   ----------
   -- Call --
   ----------

   procedure Call
     (Method, Target : String;
      Headers        : String := "";
      Content        : String := "")
   is
      Sock   : constant Net.Socket_Access := Net.Socket (False);
      Copy   : Net.Socket_Access := Sock;
      Answer : Unbounded_String;
      First  : Positive := 1;
      Last   : Natural;
   begin
      Put_Line ("* " & Method & ' ' & Target);

      Sock.Connect
        (Net.Localhost (Server.Status.Is_IPv6 (WS)), Server.Status.Port (WS));
      Sock.Set_Timeout (10.0);

      Sock.Send
        (Translator.To_Stream_Element_Array
           (Method & ' ' & Target & " HTTP/1.1" & CRLF
            & "Host: localhost" & CRLF
            & "Connection: close" & CRLF
            & Headers & CRLF & Content));

      begin
         loop
            Append (Answer, Translator.To_String (Sock.Receive));
         end loop;
      exception
         when Net.Socket_Error =>
            --  Closed by the server
            null;
      end;

      Net.Free (Copy);

      --  Output the status, some headers and the body

      loop
         Last := Index (Answer, CRLF, First);
         exit when Last <= First;

         declare
            Line : constant String := Slice (Answer, First, Last - 1);
         begin
            if First = 1
              or else Utils.Match (Line, Messages.Allow_Token & ':')
              or else Utils.Match (Line, Messages.Content_Type_Token & ':')
            then
               Put_Line ("  " & Line);
            end if;
         end;

         First := Last + 2;
      end loop;

      if Last /= 0 and then Last + 2 <= Length (Answer) then
         Put_Line ("  " & Slice (Answer, Last + 2, Length (Answer)));
      end if;
   end Call;

   ---------------
   -- Error_Log --
   ---------------

   procedure Error_Log (Message : String) is
      Name  : constant String := Exceptions.Exception_Name (Internal'Identity);
      Other : constant String :=
                Exceptions.Exception_Name (Hook_Failure'Identity);
   begin
      if Strings.Fixed.Index (Message, "raised") = 0 then
         --  Not an exception
         return;
      end if;

      Put_Line
        ("  error log:"
         & (if Strings.Fixed.Index (Message, Name) /= 0
            then " Internal" else "")
         & (if Strings.Fixed.Index (Message, Other) /= 0
            then " Hook_Failure" else "")
         & (if Strings.Fixed.Index (Message, "the password") /= 0
            then ", with message" else ""));
   end Error_Log;

   ---------------
   -- Get_Raise --
   ---------------

   function Get_Raise
     (Request : Status.Data;
      Path    : AWS.Parameters.List) return Response.Data
   is
      Kind : constant String := Path.Get ("kind");
   begin
      if Kind = "bad" then
         --  Not in UTF-8
         raise Route.Bad_Request
           with "wrong ""id"" \" & ASCII.LF & Character'Val (233);
      elsif Kind = "not_found" then
         raise Not_Found with "order 12";
      elsif Kind = "hook" then
         raise Hook_Failure with "the password";
      elsif Kind = "other" then
         raise Internal with "the password";
      end if;

      return Root (Request, Path);
   end Get_Raise;

   --------------
   -- On_Error --
   --------------

   function On_Error
     (Request : Status.Data;
      Error   : Exceptions.Exception_Occurrence) return Response.Data
   is
      use type Exceptions.Exception_Id;
      Id : constant Exceptions.Exception_Id :=
             Exceptions.Exception_Identity (Error);
   begin
      if Id = Not_Found'Identity then
         return Response.Problem.Build
           (Messages.S404,
            Detail   => Exceptions.Exception_Message (Error),
            Title    => "Unknown order",
            Type_URI => "urn:aws:unknown-order",
            Instance => Status.Encoded_Path (Request));

      elsif Id = Hook_Failure'Identity then
         raise Hook_Failure with "in hook";

      else
         return Response.Empty;
      end if;
   end On_Error;

   ------------
   -- Output --
   ------------

   procedure Output (R : Response.Data) is
   begin
      Put_Line
        ("  " & Messages.Image (Response.Status_Code (R))
         & ' ' & Response.Content_Type (R)
         & (if Response.Has_Header (R, Messages.Allow_Token)
            then " allow=[" & Response.Header (R, Messages.Allow_Token) & ']'
            else ""));

      if not Response.Is_Empty (R)
        and then String'(Response.Message_Body (R)) /= ""
      then
         Put_Line ("  " & Response.Message_Body (R));
      end if;
   end Output;

   -----------------
   -- Test_Client --
   -----------------

   procedure Test_Client (Version : HTTP_Protocol) is
      Connection : Client.HTTP_Connection;
      R          : Response.Data;

      procedure Get (URI : String);

      procedure Post (URI, Content_Type, Data : String);

      ---------
      -- Get --
      ---------

      procedure Get (URI : String) is
      begin
         Put_Line ("* GET " & URI);
         Client.Get (Connection, R, URI);
         Output (R);
      end Get;

      ----------
      -- Post --
      ----------

      procedure Post (URI, Content_Type, Data : String) is
      begin
         Put_Line
           ("* POST " & URI & ' ' & Content_Type & Data'Length'Image);
         Client.Post (Connection, R, Data, Content_Type, URI);
         Output (R);
      end Post;

   begin
      New_Line;
      Put_Line ("== client " & Version'Image);

      Client.Create
        (Connection, Server.Status.Local_URL (WS),
         Timeouts     => Client.Timeouts (Each => 10.0),
         HTTP_Version => Version);

      Get ("/orders");
      Get ("/orders/12?q=a+b");
      Get ("/orders/a%2Fb+c%2541/lines/%3F1");
      Get ("/orders/latest");
      Get ("/nothing");
      Get ("/raise/other");

      Put_Line ("* HEAD /orders/12");
      Client.Head (Connection, R, "/orders/12");
      Output (R);

      Put_Line ("* DELETE /orders");
      Client.Delete (Connection, R, "", "/orders");
      Output (R);

      Post ("/orders", MIME.Application_JSON, "{}");
      Post ("/orders", "Application/JSON; charset=utf-8", "{}");
      Post ("/orders", MIME.Text_Plain, "{}");
      Post ("/orders", MIME.Application_JSON, "");
      Post
        ("/orders", MIME.Application_JSON, Strings.Fixed."*" (200, ' '));

      Client.Close (Connection);
   end Test_Client;

   -----------------
   -- Test_Errors --
   -----------------

   procedure Test_Errors is
   begin
      New_Line;
      Put_Line ("== methods and errors");

      Call ("DELETE", "/orders/12");
      Call ("PATCH", "/orders/12", JSON & "Content-Length: 2" & CRLF, "{}");
      Call ("PATCH", "/orders");
      Call ("PATCH", "/nothing");
      Call ("patch", "/orders/12");
      Call ("PURGE", "/orders/12");
      Call ("PURGE", "/nothing");
      Call ("PUT", "/orders/12");
      Call ("DELETE", "/orders/latest");
      Call ("OPTIONS", "/orders");
      Call ("HEAD", "/orders");
      Call ("HEAD", "/head");
      Call ("GET", "/head");
      Call ("POST", "/orders", "Content-Length: 2" & CRLF, "{}");
      Call ("POST", "/orders",
            JSON & "Transfer-Encoding: chunked" & CRLF,
            "2" & CRLF & "{}" & CRLF & "0" & CRLF & CRLF);
      Call ("POST", "/orders",
            "Content-Type: text/plain" & CRLF
            & "Transfer-Encoding: chunked" & CRLF,
            "2" & CRLF & "{}" & CRLF & "0" & CRLF & CRLF);

      Call ("GET", "/raise/bad");
      Call ("GET", "/raise/not_found");
      Call ("GET", "/raise/hook");
      Call ("GET", "/raise/other");
   end Test_Errors;

   ----------------
   -- Test_Paths --
   ----------------

   procedure Test_Paths is
   begin
      New_Line;
      Put_Line ("== paths");

      Call ("GET", "/");
      Call ("GET", "/orders");
      Call ("GET", "/orders?q=1/2");
      Call ("GET", "/orders/");
      Call ("GET", "/orders/12");
      Call ("GET", "/orders/latest");
      Call ("GET", "/orders/l%61test");
      Call ("GET", "/orders/Latest");
      Call ("GET", "/orders/12/lines/3");
      Call ("GET", "/orders/latest/lines/3");
      Call ("GET", "/orders/12/lines");
      Call ("GET", "/orders//lines/3");

      --  Encoded characters, they are to be decoded only once

      Call ("GET", "/orders/a%2Fb%20c");
      Call ("GET", "/orders/a+b");
      Call ("GET", "/orders/%2541");
      Call ("GET", "/orders/a%3Fb");
      Call ("GET", "/orders/50%");

      --  Dot segments

      Call ("GET", "/orders/.");
      Call ("GET", "/orders/%2E%2e");
      Call ("GET", "/orders/...");

      --  Absolute URI (RFC 9112, 3.2.2)

      Call ("GET", "http://localhost/orders/12?q=1");
      Call ("GET", "http://localhost");
   end Test_Paths;

   -------------------
   -- Test_Register --
   -------------------

   procedure Test_Register is

      procedure Wrong (Method, Path : String);
      --  Register a wrong route

      -----------
      -- Wrong --
      -----------

      procedure Wrong (Method, Path : String) is
      begin
         Route.Register
           (H, Method, Path, Get_Item'Unrestricted_Access);
         Put_Line (Method & ' ' & Path & " registered!");
      exception
         when E : Route.Route_Error =>
            Put_Line (Exceptions.Exception_Message (E));
      end Wrong;

   begin
      New_Line;
      Put_Line ("== register");

      Wrong ("GET", "");
      Wrong ("GET", "orders");
      Wrong ("GET", "/a/{id");
      Wrong ("GET", "/a/{}");
      Wrong ("GET", "/a/{id}.json");
      Wrong ("GET", "/a/{id}/{id}");
      Wrong ("GET", "/orders/{id}");
      Wrong ("PUT", "/orders/{name}");
      Wrong ("", "/a");
      Wrong ("GET ", "/a");

      begin
         Route.Unregister (H, "PUT", "/orders");
      exception
         when E : Route.Route_Error =>
            Put_Line (Exceptions.Exception_Message (E));
      end;
   end Test_Register;

begin
   Route.Register (H, "GET", "/", Root'Unrestricted_Access);
   Route.Register
     (H, "GET", "/orders/{id}/lines/{line}", Get_Line'Unrestricted_Access);
   Route.Register
     (H, "GET", "/orders/latest/lines/{line}",
      Get_Latest_Line'Unrestricted_Access);
   Route.Register (H, "GET", "/orders", Get_List'Unrestricted_Access);
   Route.Register
     (H, "POST", "/orders", Post'Unrestricted_Access, MIME.Application_JSON);
   Route.Register (H, "GET", "/orders/{id}", Get_Item'Unrestricted_Access);
   Route.Register (H, "DELETE", "/orders/{id}", Remove'Unrestricted_Access);
   Route.Register
     (H, "PATCH", "/orders/{id}", Update'Unrestricted_Access,
      MIME.Application_JSON);
   Route.Register (H, "GET", "/orders/latest", Get_Latest'Unrestricted_Access);
   Route.Register (H, "HEAD", "/head", Head_Only'Unrestricted_Access);
   Route.Register (H, "GET", "/raise/{kind}", Get_Raise'Unrestricted_Access);
   Route.Set_Exception_Handler (H, On_Error'Unrestricted_Access);

   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);
   Config.Set.Upload_Size_Limit (CNF, 100);

   Server.Log.Start_Error (WS, Error_Log'Unrestricted_Access, "error");
   Server.Start (WS, H, CNF);

   Test_Paths;
   Test_Errors;
   Test_Client (HTTPv1);
   Test_Client (HTTPv2);
   Test_Register;

   --  Another configuration

   New_Line;
   Put_Line ("== default callback");

   Route.Unregister (H, "GET", "/orders/latest");
   Route.Unregister (H, "DELETE", "/orders/{id}");
   Route.Register_Default_Callback
     (H, Dispatchers.Callback.Create (Default'Unrestricted_Access));
   Server.Set (WS, H);

   Call ("GET", "/orders/latest");
   Call ("DELETE", "/orders/12");
   Call ("GET", "/nothing%20here?q=1");
   Call ("PURGE", "/nothing");

   Server.Shutdown (WS);

exception
   when E : others =>
      Put_Line ("Main task " & Exceptions.Exception_Information (E));
      Server.Shutdown (WS);
end Dispatch_Route;
