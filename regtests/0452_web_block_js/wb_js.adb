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

--  Check the JavaScript runtime of the Web Blocks (web_elements/javascripts)
--  with a real Web browser. The page simulates the user, checks the resulting
--  document and sends back the results. The browser is given by the variable
--  AWS_TEST_BROWSER, set by the testsuite.

with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Services.Web_Block.Context;
with AWS.Services.Web_Block.Registry;
with AWS.Status;
with AWS.Templates;
with AWS.Utils;

with GNAT.OS_Lib;

procedure WB_JS is

   use Ada;
   use Ada.Strings.Unbounded;
   use AWS;
   use AWS.Services;
   use GNAT;

   Max_Wait : constant Duration := 90.0;
   --  Maximum time to wait for each page to be checked

   WS  : Server.HTTP;
   Cfg : Config.Object;

   protected Results is

      procedure Put (Page, Lines : String);
      --  Set the results of a page

      entry Get (Page, Lines : out Unbounded_String);
      --  Get the results of a page, wait for them if needed

   private
      Ready : Boolean := False;
      P, L  : Unbounded_String;
   end Results;

   function CB (Request : Status.Data) return Response.Data;

   procedure Count
     (Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set;
      Increment    :                 Integer);
   --  Update the counter kept in the context

   function Echo (Request : Status.Data) return String;
   --  Returns the URI and the parameters of the request

   function Encode (Str : String) return String;
   --  Encode Str for an XML document

   function Has_Prefix (Str, Prefix : String) return Boolean;

   procedure Next
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Previous
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Run (Page : String);
   --  Run the browser on this page and output the results

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      URI : constant String := Status.URI (Request);
      Set : Templates.Translate_Set;
   begin
      if Has_Prefix (URI, "/we_js/") then
         return Response.Build
           (MIME.Text_Javascript,
            String'(Templates.Parse (URI (URI'First + 1 .. URI'Last))));

      elsif URI = "/checks.js" then
         return Response.File (MIME.Text_Javascript, "checks.js");

      elsif URI = "/result" then
         Results.Put
           (Status.Parameter (Request, "page"),
            Status.Parameter (Request, "lines"));
         return Response.Build (MIME.Text_Plain, "ok");

      elsif URI = "/onclick$fail" then
         return Response.Build
           (MIME.Text_Plain, "failure", Status_Code => Messages.S500);

      elsif URI = "/compat_js" then
         return Response.Build
           (MIME.Text_Javascript, "window.compat_js = 1;");

      elsif URI = "/compat_json" then
         return Response.Build (MIME.Application_JSON, "{""n"": 12}");

      elsif URI = "/compat_script" then
         return Response.Build
           (MIME.Text_HTML, "<b>x</b><script>ran += ""s"";</script>");

      elsif URI = "/slow" then
         delay 0.5;
         return Web_Block.Registry.Build (URI, Request, Set);

      elsif Has_Prefix (URI, "/onclick$html_")
        or else Has_Prefix (URI, "/oninput$html_")
        or else URI = "/echo_html"
      then
         return Response.Build (MIME.Text_HTML, Echo (Request));

      elsif Has_Prefix (URI, "/echo_")
        or else Has_Prefix (URI, "/onclick$echo_")
        or else Has_Prefix (URI, "/onchange$echo_")
        or else Has_Prefix (URI, "/onsubmit$echo_")
        or else Has_Prefix (URI, "/onclick$xml_")
      then
         return Response.Build
           (MIME.Text_XML,
            "<response><replace id=""out"">"
            & Encode (Encode (Echo (Request))) & "</replace></response>");

      else
         Templates.Insert
           (Set,
            Templates.Assoc
              ("HOST", "localhost:" & Utils.Image
                 (Server.Status.Port (WS))));
         return Web_Block.Registry.Build (URI, Request, Set);
      end if;
   end CB;

   -----------
   -- Count --
   -----------

   procedure Count
     (Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set;
      Increment    :                 Integer)
   is
      N : constant Integer :=
            (if Context.Exist ("N")
             then Integer'Value (Context.Get_Value ("N"))
             else 0) + Increment;
   begin
      Context.Set_Value ("N", Utils.Image (N));
      Templates.Insert (Translations, Templates.Assoc ("COUNTER", N));
   end Count;

   ----------
   -- Echo --
   ----------

   function Echo (Request : Status.Data) return String is
      use type Status.Request_Method;

      Result : Unbounded_String := To_Unbounded_String (Status.URI (Request));
   begin
      if Status.Method (Request) = Status.POST then
         Insert (Result, 1, "POST ");
      end if;

      for Name of Status.Parameters (Request).Get_Names loop
         if Name /= "CTX_WB" then
            for Value of
              Status.Parameters (Request).Get_Values (To_String (Name))
            loop
               Append (Result, " " & Name & "=" & Value);
            end loop;
         end if;
      end loop;

      return To_String (Result);
   end Echo;

   ------------
   -- Encode --
   ------------

   function Encode (Str : String) return String is
      Result : Unbounded_String;
   begin
      for C of Str loop
         case C is
            when '&'    => Append (Result, "&amp;");
            when '<'    => Append (Result, "&lt;");
            when others => Append (Result, C);
         end case;
      end loop;

      return To_String (Result);
   end Encode;

   ----------------
   -- Has_Prefix --
   ----------------

   function Has_Prefix (Str, Prefix : String) return Boolean is
     (Str'Length >= Prefix'Length
      and then Str (Str'First .. Str'First + Prefix'Length - 1) = Prefix);

   ----------
   -- Next --
   ----------

   procedure Next
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request);
   begin
      Count (Context, Translations, +1);
   end Next;

   --------------
   -- Previous --
   --------------

   procedure Previous
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request);
   begin
      Count (Context, Translations, -1);
   end Previous;

   -------------
   -- Results --
   -------------

   protected body Results is

      ---------
      -- Get --
      ---------

      entry Get (Page, Lines : out Unbounded_String) when Ready is
      begin
         Page  := P;
         Lines := L;
         Ready := False;
      end Get;

      ---------
      -- Put --
      ---------

      procedure Put (Page, Lines : String) is
      begin
         P     := To_Unbounded_String (Page);
         L     := To_Unbounded_String (Lines);
         Ready := True;
      end Put;

   end Results;

   ---------
   -- Run --
   ---------

   procedure Run (Page : String) is
      use type OS_Lib.Process_Id;

      Browser : constant String :=
                  Environment_Variables.Value ("AWS_TEST_BROWSER");
      Profile : constant String :=
                  Directories.Full_Name ("profile_" & Page);
      Is_Root : constant Boolean :=
                  Environment_Variables.Value ("USER", "root") = "root";
      Args    : OS_Lib.Argument_List :=
                  [new String'("--headless"),
                   new String'("--disable-gpu"),
                   new String'("--no-first-run"),
                   new String'("--disable-background-networking"),
                   new String'
                     (if Is_Root then "--no-sandbox" else "--disable-sync"),
                   new String'("--user-data-dir=" & Profile),
                   new String'
                     ("http://localhost:"
                      & Utils.Image (Server.Status.Port (WS)) & "/" & Page)];
      Pid     : OS_Lib.Process_Id;
      Title   : Unbounded_String;
      Lines   : Unbounded_String;
   begin
      Pid := OS_Lib.Non_Blocking_Spawn
        (Browser, Args, Output_File => "browser_" & Page & ".log");

      if Pid = OS_Lib.Invalid_Pid then
         Text_IO.Put_Line ("cannot start the browser");

      else
         select
            Results.Get (Title, Lines);
            Text_IO.Put_Line ("== " & To_String (Title));
            Text_IO.Put_Line (To_String (Lines));
         or
            delay Max_Wait;
            Text_IO.Put_Line ("no result for the page " & Page);
         end select;

         OS_Lib.Kill_Process_Tree (Pid);
      end if;

      for A of Args loop
         OS_Lib.Free (A);
      end loop;
   end Run;

begin
   Web_Block.Registry.Register ("/aws", "page_aws.thtml", null);
   Web_Block.Registry.Register ("/compat", "page_compat.thtml", null);
   Web_Block.Registry.Register ("/dollar", "page_dollar.thtml", null);
   Web_Block.Registry.Register ("/prototype", "page_prototype.thtml", null);
   Web_Block.Registry.Register ("/slow", "slow.thtml", null);
   Web_Block.Registry.Register
     ("/onclick$acount", "h_counter.thtml", Next'Unrestricted_Access,
      Context_Required => True);
   Web_Block.Registry.Register
     ("/onclick$next", "r_counter.txml", Next'Unrestricted_Access,
      Content_Type => MIME.Text_XML, Context_Required => True);
   Web_Block.Registry.Register
     ("/onclick$previous", "r_counter.txml", Previous'Unrestricted_Access,
      Content_Type => MIME.Text_XML, Context_Required => True);

   Config.Set.Server_Host (Cfg, "localhost");
   Config.Set.Server_Port (Cfg, 0);
   Config.Set.Max_Connection (Cfg, 10);

   Server.Start (WS, CB'Unrestricted_Access, Cfg);

   Run ("aws");
   Run ("compat");
   Run ("dollar");
   Run ("prototype");

   Server.Shutdown (WS);
end WB_JS;
