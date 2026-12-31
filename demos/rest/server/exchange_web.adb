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

with Ada.Long_Float_Text_IO;
with Ada.Strings.Fixed;

with AWS.Messages;
with AWS.MIME;
with AWS.Parameters;
with AWS.Response.Problem;
with AWS.Response.Set;
with AWS.Services.Web_Block.Context;
with AWS.Services.Web_Block.Registry;
with AWS.Status;
with AWS.Templates;

with Exchange;

package body Exchange_Web is

   use Ada;
   use AWS;
   use AWS.Services;
   use AWS.Templates;

   Runtime_Dir : constant String := "../../../web_elements/javascripts/";
   --  Location of the AWS JavaScript runtime

   JSON : constant String := "-H ""Content-Type: application/json"" ";
   --  The option of curl to send a JSON document

   --  The current conversion is kept in the context of the page, as entered by
   --  the user.

   Given_Key  : constant String := "GIVEN";
   Source_Key : constant String := "SOURCE";
   Target_Key : constant String := "TARGET";

   --  The page and its web blocks

   procedure Convert_Block
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   procedure Orders_Block
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   procedure Page
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   procedure Rates_Block
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   --  The answers to the actions

   procedure On_Cancel
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   procedure On_Convert
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   procedure On_Order
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   procedure On_Rate
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set);

   --  The callbacks of the routes

   function Build
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data;
   --  Return the page or the answer to an action

   function Runtime
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data;
   --  Return a file of the AWS JavaScript runtime

   function Style
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data;
   --  Return the style sheet

   --  Utilities

   function Current (Context : Web_Block.Context.Object) return Exchange.Order;
   --  Return the current conversion, raises Constraint_Error if not valid

   function Image (Value : Long_Float; Aft : Positive := 2) return String;
   --  Return the image of Value without exponent

   function Image
     (Value : Exchange.Amount; Code : Exchange.Currency) return String
   is (Image (Long_Float (Value)) & ' ' & Code'Image);

   procedure Insert_Orders (Translations : in out Translate_Set);
   --  Insert the list of orders

   procedure Set_Context
     (Context : in out Web_Block.Context.Object; Request : Status.Data);
   --  Set the current conversion with the parameters of the request

   procedure Set_Message
     (Translations : in out Translate_Set;
      Message      : String;
      Error        : Boolean := False);
   --  Set the message displayed as result of an action

   procedure Set_REST
     (Translations : in out Translate_Set;
      Request      : Status.Data;
      Path         : String;
      Options      : String := "");
   --  Set the command to do the same with the REST service

   procedure Set_Result
     (Translations : in out Translate_Set;
      Context      : Web_Block.Context.Object);
   --  Set the text with the result of the current conversion or the error

   Too_Large    : constant String := "The converted amount is too large.";

   Wrong_Amount : constant String :=
                    "The amount must be between 0 and 1000000000.";

   Wrong_Rate   : constant String :=
                    "The rate must be between 0.0001 and 1000000.";

   -----------
   -- Build --
   -----------

   function Build
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data
   is
      pragma Unreferenced (Path);
      Answer : Response.Data :=
                 Web_Block.Registry.Build
                   (Status.URI (Request), Request, Null_Set,
                    Cache_Control => Messages.Prevent_Cache);
   begin
      --  No inline script nor style is needed

      Response.Set.Add_Header
        (Answer, "Content-Security-Policy", "default-src 'self'");

      return Answer;
   end Build;

   -------------------
   -- Convert_Block --
   -------------------

   procedure Convert_Block
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set)
   is
      pragma Unreferenced (Request);
      Codes : Tag;
   begin
      for Code in Exchange.Currency loop
         Codes := @ & Code'Image;
      end loop;

      Insert (Translations, Assoc ("CODE", Codes));
      Insert (Translations, Assoc ("GIVEN", Context.Get_Value (Given_Key)));
      Insert (Translations, Assoc ("SOURCE", Context.Get_Value (Source_Key)));
      Insert (Translations, Assoc ("TARGET", Context.Get_Value (Target_Key)));

      Set_Result (Translations, Context.all);
   end Convert_Block;

   -------------
   -- Current --
   -------------

   function Current
     (Context : Web_Block.Context.Object) return Exchange.Order
   is (Source => Exchange.Currency'Value (Context.Get_Value (Source_Key)),
       Target => Exchange.Currency'Value (Context.Get_Value (Target_Key)),
       Given  => Exchange.Amount'Value (Context.Get_Value (Given_Key)));

   -----------
   -- Image --
   -----------

   function Image (Value : Long_Float; Aft : Positive := 2) return String is
      Result : String (1 .. 20);
   begin
      Long_Float_Text_IO.Put (Result, Value, Aft => Aft, Exp => 0);
      return Strings.Fixed.Trim (Result, Strings.Left);
   end Image;

   -------------------
   -- Insert_Orders --
   -------------------

   procedure Insert_Orders (Translations : in out Translate_Set) is
      Ids, Given, Received : Tag;
   begin
      for R of Exchange.Orders loop
         Ids      := @ & Integer (R.Id);
         Given    := @ & Image (R.Request.Given, R.Request.Source);
         Received := @ & Image (R.Received, R.Request.Target);
      end loop;

      Insert (Translations, Assoc ("COUNT", Size (Ids)));
      Insert (Translations, Assoc ("ID", Ids));
      Insert (Translations, Assoc ("GIVEN", Given));
      Insert (Translations, Assoc ("RECEIVED", Received));
   end Insert_Orders;

   ---------------
   -- On_Cancel --
   ---------------

   procedure On_Cancel
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set)
   is
      pragma Unreferenced (Context);
      Id : constant String := Status.Parameter (Request, "id");
   begin
      Set_REST (Translations, Request, "orders/" & Id, "-X DELETE ");

      begin
         Exchange.Cancel (Exchange.Order_Id'Value (Id));
         Set_Message (Translations, "Order " & Id & " is canceled.");
      exception
         when Constraint_Error | Exchange.Unknown_Order =>
            --  It may have been canceled with the REST service

            Set_Message
              (Translations, "There is no order " & Id & '.', Error => True);
      end;

      Insert_Orders (Translations);
   end On_Cancel;

   ----------------
   -- On_Convert --
   ----------------

   procedure On_Convert
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set) is
   begin
      Set_Context (Context.all, Request);
      Set_Result (Translations, Context.all);
      Set_REST
        (Translations, Request,
         "convert/" & Context.Get_Value (Source_Key)
         & "/" & Context.Get_Value (Target_Key)
         & "?Given=" & Context.Get_Value (Given_Key));
   end On_Convert;

   --------------
   -- On_Order --
   --------------

   procedure On_Order
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set) is
   begin
      Set_Context (Context.all, Request);
      Set_REST
        (Translations, Request, "orders",
         JSON & "-d '{""Source"": """ & Context.Get_Value (Source_Key)
         & """, ""Target"": """ & Context.Get_Value (Target_Key)
         & """, ""Given"": " & Context.Get_Value (Given_Key) & "}' ");

      declare
         Receipt : constant Exchange.Receipt :=
                     Exchange.Create (Current (Context.all));
      begin
         Set_Message
           (Translations,
            "Order" & Receipt.Id'Image & " is recorded.");
      end;

      Insert_Orders (Translations);

   exception
      when Constraint_Error =>
         Set_Message (Translations, Wrong_Amount, Error => True);
         Insert_Orders (Translations);

      when Exchange.Amount_Error =>
         Set_Message (Translations, Too_Large, Error => True);
         Insert_Orders (Translations);
   end On_Order;

   -------------
   -- On_Rate --
   -------------

   procedure On_Rate
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set)
   is
      Code  : constant String := Status.Parameter (Request, "code");
      Value : constant String := Status.Parameter (Request, "rate_" & Code);
   begin
      Set_REST
        (Translations, Request, "rates/" & Code,
         "-X PUT " & JSON & "-d '{""Value"": " & Value & "}' ");

      Exchange.Set_Rate
        (Exchange.Currency'Value (Code), Exchange.Rate_Value'Value (Value));

      Set_Message (Translations, "The rate of " & Code & " is changed.");

      --  The rate may be used by the current conversion. There is none if the
      --  context has expired.

      if Context.Exist (Given_Key) then
         Set_Result (Translations, Context.all);
      end if;

   exception
      when Constraint_Error =>
         Set_Message (Translations, Wrong_Rate, Error => True);
   end On_Rate;

   ------------------
   -- Orders_Block --
   ------------------

   procedure Orders_Block
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Insert_Orders (Translations);
   end Orders_Block;

   ----------
   -- Page --
   ----------

   procedure Page
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set) is
   begin
      if not Context.Exist (Given_Key) then
         Context.Set_Value (Given_Key, "100");
         Context.Set_Value (Source_Key, "EUR");
         Context.Set_Value (Target_Key, "USD");
      end if;

      Set_REST (Translations, Request, "rates");
   end Page;

   -----------------
   -- Rates_Block --
   -----------------

   procedure Rates_Block
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Translate_Set)
   is
      pragma Unreferenced (Request, Context);
      use type Exchange.Currency;
      Codes, Values : Tag;
   begin
      for R of Exchange.Rates loop
         if R.Code /= Exchange.EUR then
            Codes  := @ & R.Code'Image;
            Values := @ & Image (Long_Float (R.Value), Aft => 4);
         end if;
      end loop;

      Insert (Translations, Assoc ("CODE", Codes));
      Insert (Translations, Assoc ("RATE", Values));
   end Rates_Block;

   --------------
   -- Register --
   --------------

   procedure Register (Dispatcher : in out Exchange_REST.CB.Handler) is
      use Web_Block.Registry;
   begin
      Register ("/", "web/page.thtml", Page'Access);
      Register ("CONVERT_BLOCK", "web/convert.thtml", Convert_Block'Access);
      Register ("ORDERS_BLOCK", "web/orders.thtml", Orders_Block'Access);
      Register ("RATES_BLOCK", "web/rates.thtml", Rates_Block'Access);

      Register
        ("/web/cancel", "web/r_orders.txml", On_Cancel'Access, MIME.Text_XML);
      Register
        ("/web/convert", "web/r_convert.txml", On_Convert'Access,
         MIME.Text_XML);
      Register
        ("/web/order", "web/r_orders.txml", On_Order'Access, MIME.Text_XML);
      Register
        ("/web/rate", "web/r_rate.txml", On_Rate'Access, MIME.Text_XML);

      Dispatcher.Register ("GET", "/", Build'Access);
      Dispatcher.Register ("POST", "/web/cancel", Build'Access);
      Dispatcher.Register ("POST", "/web/convert", Build'Access);
      Dispatcher.Register ("POST", "/web/order", Build'Access);
      Dispatcher.Register ("POST", "/web/rate", Build'Access);

      Dispatcher.Register ("GET", "/exchange.css", Style'Access);
      Dispatcher.Register ("GET", "/we_js/{file}", Runtime'Access);
   end Register;

   -------------
   -- Runtime --
   -------------

   function Runtime
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data
   is
      pragma Unreferenced (Request);
      File : constant String := Path.Get ("file");
   begin
      --  File is decoded and can contain a slash, accept only what is needed

      if File in "aws_kernel.tjs" | "aws_compat.tjs" then
         return Response.Build
           (MIME.Text_Javascript, String'(Parse (Runtime_Dir & File)));
      else
         return Response.Problem.Build (Messages.S404);
      end if;
   end Runtime;

   -----------------
   -- Set_Context --
   -----------------

   procedure Set_Context
     (Context : in out Web_Block.Context.Object; Request : Status.Data) is
   begin
      Context.Set_Value (Given_Key, Status.Parameter (Request, "given"));
      Context.Set_Value (Source_Key, Status.Parameter (Request, "source"));
      Context.Set_Value (Target_Key, Status.Parameter (Request, "target"));
   end Set_Context;

   -----------------
   -- Set_Message --
   -----------------

   procedure Set_Message
     (Translations : in out Translate_Set;
      Message      : String;
      Error        : Boolean := False) is
   begin
      Insert (Translations, Assoc ("MESSAGE", Message));
      Insert
        (Translations, Assoc ("STATUS", (if Error then "error" else "ok")));
   end Set_Message;

   --------------
   -- Set_REST --
   --------------

   procedure Set_REST
     (Translations : in out Translate_Set;
      Request      : Status.Data;
      Path         : String;
      Options      : String := "") is
   begin
      Insert
        (Translations,
         Assoc
           ("REST",
            "curl " & Options
            & """http://" & Status.Host (Request) & "/api/" & Path & '"'));
   end Set_REST;

   ----------------
   -- Set_Result --
   ----------------

   procedure Set_Result
     (Translations : in out Translate_Set;
      Context      : Web_Block.Context.Object)
   is
      procedure Set (Status, Text : String);
      --  Set the variables for the result

      ---------
      -- Set --
      ---------

      procedure Set (Status, Text : String) is
      begin
         Insert (Translations, Assoc ("RESULT_STATUS", Status));
         Insert (Translations, Assoc ("RESULT", Text));
      end Set;

      Item : Exchange.Order;
   begin
      Item := Current (Context);

      Set ("ok",
           Image (Item.Given, Item.Source) & " = "
           & Image
               (Exchange.Convert (Item.Source, Item.Target, Item.Given),
                Item.Target));
   exception
      when Constraint_Error =>
         Set ("error", Wrong_Amount);

      when Exchange.Amount_Error =>
         Set ("error", Too_Large);
   end Set_Result;

   -----------
   -- Style --
   -----------

   function Style
     (Request : Status.Data;
      Path    : Parameters.List) return Response.Data
   is
      pragma Unreferenced (Request, Path);
   begin
      return Response.File (MIME.Text_CSS, "web/exchange.css");
   end Style;

end Exchange_Web;
