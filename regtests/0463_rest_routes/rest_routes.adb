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

--  Test the routes given by the REST annotations of the package Orders, the
--  parameters are in the path, the query and the body.

with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.Messages;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Log;
with AWS.Server.Status;

with Orders_REST.CB;

procedure REST_Routes is

   use Ada.Text_IO;
   use AWS;

   WS  : Server.HTTP;
   CNF : Config.Object;
   H   : Orders_REST.CB.Handler;

   procedure Delete (URI : String);

   procedure Error_Log (Message : String) is null;
   --  Callback for the error log

   procedure Get (URI : String);

   procedure Output (Method, URI : String; R : Response.Data);
   --  Output the request, and the status and content of the answer

   procedure Patch (URI, Content : String);

   procedure Post (URI, Content : String);

   procedure Put (URI, Content : String);

   function URL (URI : String) return String is
     (Server.Status.Local_URL (WS) & URI);

   ------------
   -- Delete --
   ------------

   procedure Delete (URI : String) is
   begin
      Output ("DELETE", URI, Client.Delete (URL (URI), ""));
   end Delete;

   ---------
   -- Get --
   ---------

   procedure Get (URI : String) is
   begin
      Output ("GET", URI, Client.Get (URL (URI)));
   end Get;

   ------------
   -- Output --
   ------------

   procedure Output (Method, URI : String; R : Response.Data) is
      Content : constant String := Response.Message_Body (R);
   begin
      Put_Line
        (Method & ' ' & URI & " -> "
         & Messages.Image (Response.Status_Code (R))
         & (if Content = "" then "" else ' ' & Content));
   end Output;

   -----------
   -- Patch --
   -----------

   procedure Patch (URI, Content : String) is
   begin
      Output
        ("PATCH", URI,
         Client.Patch (URL (URI), Content, MIME.Application_JSON));
   end Patch;

   ----------
   -- Post --
   ----------

   procedure Post (URI, Content : String) is
   begin
      Output
        ("POST", URI,
         Client.Post (URL (URI), Content, MIME.Application_JSON));
   end Post;

   ---------
   -- Put --
   ---------

   procedure Put (URI, Content : String) is
      Headers : Client.Header_List;
   begin
      Headers.Add (Messages.Content_Type_Token, MIME.Application_JSON);

      Output
        ("PUT", URI, Client.Put (URL (URI), Content, Headers => Headers));
   end Put;

begin
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);

   Orders_REST.CB.Register (H);
   Server.Log.Start_Error (WS, Error_Log'Unrestricted_Access, "error");
   Server.Start (WS, H, CNF);

   Post
     ("/orders", "{""Customer"": ""A"", ""Status"": ""Pending""}");
   Post
     ("/orders", "{""Customer"": ""B"", ""Status"": ""Pending""}");
   Get ("/orders/latest");
   Get ("/orders/2");
   Put
     ("/orders/1",
      "{""Customer"": ""C"", ""Status"": ""Shipped""}");
   Get ("/orders/1");
   Get ("/orders?Status=Pending&Max=10");
   Get ("/orders?Max=1&Status=Shipped&Other=1");
   Get ("/orders/7/notes/x-y?Text=a%2Fb&Price=-1.5e1&Short=true");
   Get ("/orders/7/notes/x.y?Text=&Price=2&Short=false");

   --  There is a property for each parameter if there is more than one, and
   --  the parameter in the path cannot be changed by the body.

   Patch
     ("/orders/1",
      "{""id"": 2, ""Count"": 3,"
      & " ""Item"": {""Customer"": ""D"", ""Status"": ""Shipped""}}");

   Put
     ("/orders/1",
      "{""id"": 2, ""Customer"": ""D"", ""Status"": ""Shipped""}");
   Get ("/orders/1");
   Get ("/orders/2");
   Delete ("/orders/1");
   Get ("/orders?Status=Shipped&Max=10");
   Post ("/Orders/Ping", "");

   Put_Line ("-- errors");

   Get ("/orders/0");
   Get ("/orders/abc");
   Get ("/orders/1.5");
   Get ("/orders/99999999999");
   Get ("/orders?Status=Pending");
   Get ("/orders?status=Pending&Max=1");
   Get ("/orders?Status=Lost&Max=1");
   Get ("/orders?Status=Pending&Max=0");
   Get ("/orders?Status=Pending&Max=");
   Get ("/orders?Status=Pending&Max=null");
   Get ("/orders?Status=Pending&Max=1&Max=2");
   Get ("/orders/7/notes/x?Text=a&Price=1&Short=1");
   Put ("/orders/1", "{}");
   Put
     ("/orders/1",
      "{""Item"": {""Customer"": ""E"", ""Status"": ""Shipped""}}");
   Put ("/orders/1", "[]");
   Put ("/orders/1", "");
   Patch ("/orders/1", "{""Customer"": ""D"", ""Status"": ""Shipped""}");
   Put ("/orders", "{}");
   Post ("/Orders/Get", "{""Id"": 1}");

   Server.Shutdown (WS);
end REST_Routes;
