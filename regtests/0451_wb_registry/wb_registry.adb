------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                        Copyright (C) 2026, AdaCore                       --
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

--  Check the Web_Block registry: the required contexts, the optional groups
--  of the URL patterns, the injection of the context id and the AWS-Context
--  header.

with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.Messages;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Services.Web_Block.Context;
with AWS.Services.Web_Block.Registry;
with AWS.Status;
with AWS.Templates;

procedure WB_Registry is

   use Ada;
   use Ada.Strings.Unbounded;
   use AWS;
   use AWS.Services;

   Forged_Id : constant String := [1 .. 40 => 'a'];

   WS  : Server.HTTP;
   Cfg : Config.Object;

   function CB (Request : Status.Data) return Response.Data;
   --  Main callback. The context error page is not set if the request has the
   --  parameter "noerror".

   function Get (URI : String; CID : String := "") return String;
   --  Get the page content, CID is sent with the AWS-Context header

   function Get_CID (URI : String) return String;
   --  Get the value of the AWS-Context header of the response

   procedure Has_Context (URI : String);
   --  Check that a valid context id has been injected into the page

   procedure Params
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Parameters   :                 Web_Block.Registry.Callback_Parameters;
      Translations : in out          Templates.Translate_Set);

   procedure Start
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Value
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      No_Error : constant Boolean :=
                   Status.Parameters (Request).Exist ("noerror");
   begin
      return Web_Block.Registry.Build
        (Status.URI (Request), Request, Templates.Null_Set,
         Context_Error => (if No_Error then "" else "/error"));
   end CB;

   ---------
   -- Get --
   ---------

   function Get (URI : String; CID : String := "") return String is
      use type Messages.Status_Code;

      H : Headers.List;
      R : Response.Data;
   begin
      if CID /= "" then
         H.Add ("AWS-Context", CID);
      end if;

      R := Client.Get (Server.Status.Local_URL (WS) & URI, Headers => H);

      if Response.Status_Code (R) = Messages.S200 then
         return Strings.Fixed.Trim
           (Response.Message_Body (R),
            Left  => Strings.Maps.Null_Set,
            Right => Strings.Maps.To_Set (ASCII.CR & ASCII.LF));
      else
         return Response.Status_Code (R)'Image;
      end if;
   end Get;

   -------------
   -- Get_CID --
   -------------

   function Get_CID (URI : String) return String is
     (Response.Header
        (Client.Get (Server.Status.Local_URL (WS) & URI), "AWS-Context"));

   -----------------
   -- Has_Context --
   -----------------

   procedure Has_Context (URI : String) is
      Page  : constant String := Get (URI);
      Mark  : constant String :=
                (if Strings.Fixed.Index (Page, "<response>") /= 0
                 then "<ctx id="""
                 else "<div id=""CTX_WB"" style=""display:none"">");
      First : constant Natural := Strings.Fixed.Index (Page, Mark);
   begin
      if First = 0 then
         Text_IO.Put_Line (URI & " : no context");
      else
         declare
            F : constant Positive := First + Mark'Length;
         begin
            Text_IO.Put_Line
              (URI & " : context "
               & Web_Block.Context.Exist
                   (Web_Block.Context.Value (Page (F .. F + 39)))'Image);
         end;
      end if;
   end Has_Context;

   ------------
   -- Params --
   ------------

   procedure Params
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Parameters   :                 Web_Block.Registry.Callback_Parameters;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Templates.Insert (Translations, Templates.Assoc ("P1", Parameters (1)));
      Templates.Insert (Translations, Templates.Assoc ("P2", Parameters (2)));
   end Params;

   -----------
   -- Start --
   -----------

   procedure Start
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Translations);
   begin
      Context.Set_Value ("VALUE", "known");
   end Start;

   -----------
   -- Value --
   -----------

   procedure Value
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request);
   begin
      Templates.Insert
        (Translations,
         Templates.Assoc ("VALUE", Context.Get_Value ("VALUE")));
   end Value;

begin
   Web_Block.Registry.Register
     ("/start", "start.thtml", Start'Unrestricted_Access);
   Web_Block.Registry.Register
     ("/value", "value.thtml", Value'Unrestricted_Access,
      Context_Required => True);
   Web_Block.Registry.Register ("/error", "error.thtml", null);

   Web_Block.Registry.Register_Pattern_URL
     ("/params/", "([0-9]+)(/[a-z]+)?", "params.thtml",
      Params'Unrestricted_Access);

   Web_Block.Registry.Register ("/html", "page.thtml", null);
   Web_Block.Registry.Register
     ("/html_charset", "page.thtml", null,
      Content_Type => MIME.Text_HTML & "; charset=utf-8");
   Web_Block.Registry.Register
     ("/xml", "answer.txml", null, Content_Type => MIME.Text_XML);
   Web_Block.Registry.Register
     ("/xml_charset", "answer.txml", null,
      Content_Type => MIME.Text_XML & ";charset=utf-8");
   Web_Block.Registry.Register
     ("/other", "page.thtml", null, Content_Type => "text/html-other");

   Config.Set.Server_Host (Cfg, "localhost");
   Config.Set.Server_Port (Cfg, 0);

   Server.Start (WS, CB'Unrestricted_Access, Cfg);

   Text_IO.Put_Line ("Required context");

   declare
      Start : constant String := Get ("/start");
      CID   : constant String := Start (Start'First + 4 .. Start'Last);
   begin
      Text_IO.Put_Line ("known   : " & Get ("/value?CTX_WB=" & CID));
      Text_IO.Put_Line ("missing : " & Get ("/value"));
      Text_IO.Put_Line ("forged  : " & Get ("/value?CTX_WB=" & Forged_Id));
      Text_IO.Put_Line ("invalid : " & Get ("/value?CTX_WB=x"));

      Text_IO.New_Line;
      Text_IO.Put_Line ("Required context, no error page");
      Text_IO.Put_Line
        ("known   : " & Get ("/value?noerror=1&CTX_WB=" & CID));
      Text_IO.Put_Line ("missing : " & Get ("/value?noerror=1"));
      Text_IO.Put_Line
        ("forged  : " & Get ("/value?noerror=1&CTX_WB=" & Forged_Id));

      Text_IO.New_Line;
      Text_IO.Put_Line ("Context header");
      Text_IO.Put_Line ("known     : " & Get ("/value", CID));
      Text_IO.Put_Line ("forged    : " & Get ("/value", Forged_Id));
      Text_IO.Put_Line
        ("parameter : " & Get ("/value?CTX_WB=" & CID, Forged_Id));
      Text_IO.Put_Line
        ("returned  : " & Boolean'Image (Get_CID ("/start") = CID));
      Text_IO.Put_Line ("not found : [" & Get_CID ("/unknown") & ']');
   end;

   Text_IO.New_Line;
   Text_IO.Put_Line ("Pattern");
   Text_IO.Put_Line (Get ("/params/12/abc"));
   Text_IO.Put_Line (Get ("/params/12"));

   Text_IO.New_Line;
   Text_IO.Put_Line ("Context injection");
   Has_Context ("/html");
   Has_Context ("/html_charset");
   Has_Context ("/xml");
   Has_Context ("/xml_charset");
   Has_Context ("/other");

   Server.Shutdown (WS);
end WB_Registry;
