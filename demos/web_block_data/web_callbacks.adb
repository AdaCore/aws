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

with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Containers.Tables;
with AWS.Messages;
with AWS.MIME;
with AWS.Response.Set;
with AWS.Services.Web_Block.Context;
with AWS.Services.Web_Block.Registry;
with AWS.Templates;
with AWS.Utils;

package body Web_Callbacks is

   use Ada;
   use Ada.Strings.Unbounded;
   use AWS.Services;

   use type Templates.Tag;

   Web_JS : constant String := "/we_js/";

   type String_Access is not null access constant String;

   type Names is array (Positive range <>) of String_Access;

   Packages : constant Names :=
                [new String'("AWS.Attachments"),
                 new String'("AWS.Client"),
                 new String'("AWS.Client.Hotplug"),
                 new String'("AWS.Communication"),
                 new String'("AWS.Config"),
                 new String'("AWS.Cookie"),
                 new String'("AWS.Dispatchers"),
                 new String'("AWS.Headers"),
                 new String'("AWS.Jabber"),
                 new String'("AWS.LDAP.Client"),
                 new String'("AWS.Log"),
                 new String'("AWS.Messages"),
                 new String'("AWS.MIME"),
                 new String'("AWS.Net.WebSocket"),
                 new String'("AWS.Parameters"),
                 new String'("AWS.POP"),
                 new String'("AWS.Resources"),
                 new String'("AWS.Response"),
                 new String'("AWS.Server"),
                 new String'("AWS.Server.Push"),
                 new String'("AWS.Services.Dispatchers"),
                 new String'("AWS.Services.Download"),
                 new String'("AWS.Services.Web_Block"),
                 new String'("AWS.Session"),
                 new String'("AWS.SMTP"),
                 new String'("AWS.Status"),
                 new String'("AWS.Templates"),
                 new String'("AWS.Translator"),
                 new String'("AWS.URL")];

   procedure Set_Source
     (Translations : in out Templates.Translate_Set; Template : String);
   --  Set the variable SOURCE with the text of the template. It is displayed
   --  in the block.

   --  The blocks

   procedure Activity
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure City
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Clock
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Contact
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Counters
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Search
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Sort
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Tasks
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure Widgets
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   --  The answers to the actions

   procedure On_City
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Contact
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Counter
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Counter_New
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Search
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Slow
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Sort
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Task_Add
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Task_Delete
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   procedure On_Widget
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set);

   --  The counters and the tasks are kept in the context

   Count_Key : constant String := "COUNT";
   Tasks_Key : constant String := "TASKS";

   package Counter_Data is
     new Web_Block.Context.Generic_Data (Integer, Null_Data => 0);

   function Counter_Key (Id : String) return String is ("COUNTER_" & Id);
   --  The key for the value of the given counter

   function To_Tag (Tasks : String) return Templates.Tag;
   --  Returns the tasks, there is one per line

   --------------
   -- Activity --
   --------------

   procedure Activity
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "activity.thtml");
   end Activity;

   ----------
   -- City --
   ----------

   procedure City
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "city.thtml");
   end City;

   -----------
   -- Clock --
   -----------

   procedure Clock
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "clock.thtml");
   end Clock;

   -------------
   -- Contact --
   -------------

   procedure Contact
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "contact.thtml");
   end Contact;

   --------------
   -- Counters --
   --------------

   procedure Counters
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request);
      Ids, Values : Templates.Tag;
   begin
      --  A new page has a single counter

      if not Context.Exist (Count_Key) then
         Counter_Data.Set_Value (Context.all, Count_Key, 1);
      end if;

      for K in 1 .. Counter_Data.Get_Value (Context.all, Count_Key) loop
         Ids    := Ids & K;
         Values := Values
           & Counter_Data.Get_Value
               (Context.all, Counter_Key (Utils.Image (K)));
      end loop;

      Set_Source (Translations, "counter.thtml");
      Templates.Insert (Translations, Templates.Assoc ("ID", Ids));
      Templates.Insert (Translations, Templates.Assoc ("VALUE", Values));
   end Counters;

   ----------
   -- Main --
   ----------

   function Main (Request : Status.Data) return Response.Data is
      URI    : constant String := Status.URI (Request);
      Answer : Response.Data;
   begin
      if Strings.Fixed.Head (URI, Web_JS'Length) = Web_JS
        and then Strings.Fixed.Index (URI, "..") = 0
      then
         --  The AWS JavaScript runtime

         return Response.Build
           (MIME.Text_Javascript,
            String'(Templates.Parse
              ("../../web_elements/javascripts/"
               & URI (URI'First + Web_JS'Length .. URI'Last))));

      elsif URI = "/demo.js" then
         return Response.File (MIME.Text_Javascript, "demo.js");

      elsif URI = "/demo.css" then
         return Response.File (MIME.Text_CSS, "demo.css");

      elsif URI = "/onclick$fail" then
         return Response.Build
           (MIME.Text_HTML, "failure", Status_Code => Messages.S500);
      end if;

      Answer := Web_Block.Registry.Build
        (URI, Request, Templates.Null_Set,
         Cache_Control => Messages.Prevent_Cache);

      --  No inline script nor style is needed

      Response.Set.Add_Header
        (Answer, "Content-Security-Policy", "default-src 'self'");

      return Answer;
   end Main;

   -------------
   -- On_City --
   -------------

   procedure On_City
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Context);
      Country : constant String := Status.Parameter (Request, "country");
      Cities  : Templates.Tag;
   begin
      if Country = "FR" then
         Cities := +"Paris" & "Lyon" & "Marseille" & "Toulouse";
      elsif Country = "IT" then
         Cities := +"Roma" & "Milano" & "Napoli";
      elsif Country = "US" then
         Cities := +"New York" & "Chicago" & "Houston" & "Seattle";
      end if;

      Templates.Insert (Translations, Templates.Assoc ("CITY", Cities));
      Templates.Insert
        (Translations, Templates.Assoc ("COUNT", Templates.Size (Cities)));
      Templates.Insert
        (Translations,
         Templates.Assoc
           ("EMPTY",
            (if Templates.Size (Cities) = 0 then "true" else "false")));
   end On_City;

   ----------------
   -- On_Contact --
   ----------------

   procedure On_Contact
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Context);
      Name   : constant String := Status.Parameter (Request, "name");
      Email  : constant String := Status.Parameter (Request, "email");
      Errors : Templates.Tag;
   begin
      if Strings.Fixed.Trim (Name, Strings.Both) = "" then
         Errors := Errors & "The name is missing.";
      end if;

      if Strings.Fixed.Index (Email, "@") not in 2 .. Email'Last - 1 then
         Errors := Errors & "The e-mail is not valid.";
      end if;

      Templates.Insert (Translations, Templates.Assoc ("ERROR", Errors));
      Templates.Insert (Translations, Templates.Assoc ("NAME", Name));
      Templates.Insert
        (Translations,
         Templates.Assoc ("VALID", Templates.Size (Errors) = 0));
   end On_Contact;

   ----------------
   -- On_Counter --
   ----------------

   procedure On_Counter
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      Key : constant String := Counter_Key (Status.Parameter (Request, "id"));
      N   : constant Integer :=
              Counter_Data.Get_Value (Context.all, Key)
              + (if Status.Parameter (Request, "step") = "1" then 1 else -1);
   begin
      Counter_Data.Set_Value (Context.all, Key, N);
      Templates.Insert (Translations, Templates.Assoc ("VALUE", N));
   end On_Counter;

   --------------------
   -- On_Counter_New --
   --------------------

   procedure On_Counter_New
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request);
      Last : constant Positive :=
               Integer'Max
                 (1, Counter_Data.Get_Value (Context.all, Count_Key));
   begin
      Counter_Data.Set_Value (Context.all, Count_Key, Last + 1);

      Set_Source (Translations, "counter.thtml");
      Templates.Insert (Translations, Templates.Assoc ("LAST", Last));
      Templates.Insert
        (Translations, Templates.Assoc ("ID", Templates.Tag'(+(Last + 1))));
      Templates.Insert
        (Translations, Templates.Assoc ("VALUE", Templates.Tag'(+0)));
   end On_Counter_New;

   ---------------
   -- On_Search --
   ---------------

   procedure On_Search
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Context);
      use Ada.Characters.Handling;

      Word   : constant String :=
                 To_Lower (Status.Parameter (Request, "search"));
      Result : Templates.Tag;
   begin
      for P of Packages loop
         if Word /= ""
           and then Strings.Fixed.Index (To_Lower (P.all), Word) /= 0
         then
            Result := Result & P.all;
         end if;
      end loop;

      Templates.Insert (Translations, Templates.Assoc ("NAME", Result));
      Templates.Insert
        (Translations,
         Templates.Assoc
           ("COUNT", (if Word = "" then -1 else Templates.Size (Result))));
   end On_Search;

   -------------
   -- On_Slow --
   -------------

   procedure On_Slow
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context, Translations);
   begin
      delay 2.0;
   end On_Slow;

   -------------
   -- On_Sort --
   -------------

   procedure On_Sort
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Context);

      function Items (List : String) return String;
      --  Returns the items of the list

      -----------
      -- Items --
      -----------

      function Items (List : String) return String is
         Values : constant Containers.Tables.VString_Array :=
                    Status.Parameters (Request).Get_Values (List & "[]");
         Result : Unbounded_String;
      begin
         for V of Values loop
            Append (Result, (if Result = "" then "" else ", ") & V);
         end loop;

         return To_String (Result);
      end Items;

   begin
      Templates.Insert
        (Translations, Templates.Assoc ("TODO", Items ("todo")));
      Templates.Insert
        (Translations, Templates.Assoc ("DONE", Items ("done")));
   end On_Sort;

   -----------------
   -- On_Task_Add --
   -----------------

   procedure On_Task_Add
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      Name : constant String :=
               Strings.Fixed.Trim
                 (Status.Parameter (Request, "task"), Strings.Both);
   begin
      if Name /= "" then
         Context.Set_Value
           (Tasks_Key, Context.Get_Value (Tasks_Key) & Name & ASCII.LF);
      end if;

      Templates.Insert
        (Translations,
         Templates.Assoc ("TASK", To_Tag (Context.Get_Value (Tasks_Key))));
   end On_Task_Add;

   --------------------
   -- On_Task_Delete --
   --------------------

   procedure On_Task_Delete
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      Tasks  : constant Templates.Tag :=
                 To_Tag (Context.Get_Value (Tasks_Key));
      Line   : constant String := Status.Parameter (Request, "line");
      Result : Unbounded_String;
   begin
      for K in 1 .. Templates.Size (Tasks) loop
         if Utils.Image (K) /= Line then
            Append (Result, Templates.Item (Tasks, K) & ASCII.LF);
         end if;
      end loop;

      Context.Set_Value (Tasks_Key, To_String (Result));

      Templates.Insert
        (Translations, Templates.Assoc ("TASK", To_Tag (To_String (Result))));
   end On_Task_Delete;

   ---------------
   -- On_Widget --
   ---------------

   procedure On_Widget
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Context);
   begin
      Templates.Insert
        (Translations,
         Templates.Assoc ("ACTION", Status.Parameter (Request, "action")));
   end On_Widget;

   --------------
   -- Register --
   --------------

   procedure Register is
      use Web_Block.Registry;
   begin
      Register ("/", "page.thtml", null, MIME.Text_HTML & "; charset=utf-8");

      --  The blocks, the key is the name of the tag in page.thtml

      Register ("ACTIVITY_BLOCK", "activity.thtml", Activity'Access);
      Register ("CITY_BLOCK", "city.thtml", City'Access);
      Register ("CLOCK_BLOCK", "clock.thtml", Clock'Access);
      Register ("CONTACT_BLOCK", "contact.thtml", Contact'Access);
      Register ("COUNTERS_BLOCK", "counters.thtml", Counters'Access);
      Register ("SEARCH_BLOCK", "search.thtml", Search'Access);
      Register ("SORT_BLOCK", "sort.thtml", Sort'Access);
      Register ("TASKS_BLOCK", "tasks.thtml", Tasks'Access);
      Register ("WIDGETS_BLOCK", "widgets.thtml", Widgets'Access);

      --  The actions, the key is the URL: by default /on<event>$<id>

      Register ("/counter", "counter_value.thtml", On_Counter'Access);
      Register
        ("/counter_new", "r_counter_new.txml", On_Counter_New'Access,
         MIME.Text_XML);
      Register
        ("/oninput$search", "search_result.thtml", On_Search'Access);
      Register
        ("/onsubmit$contact", "contact_result.thtml", On_Contact'Access);
      Register
        ("/onchange$country", "r_city.txml", On_City'Access, MIME.Text_XML);
      Register
        ("/onsubmit$task_add", "r_tasks.txml", On_Task_Add'Access,
         MIME.Text_XML);
      Register
        ("/task_delete", "r_tasks.txml", On_Task_Delete'Access,
         MIME.Text_XML);
      Register ("/onsort$lists", "sort_result.thtml", On_Sort'Access);
      Register ("/widget", "r_widget.txml", On_Widget'Access, MIME.Text_XML);
      Register ("/onclick$slow", "slow.thtml", On_Slow'Access);
   end Register;

   ------------
   -- Search --
   ------------

   procedure Search
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "search.thtml");
   end Search;

   ----------------
   -- Set_Source --
   ----------------

   procedure Set_Source
     (Translations : in out Templates.Translate_Set; Template : String)
   is
      File   : Text_IO.File_Type;
      Result : Unbounded_String;
   begin
      Text_IO.Open (File, Text_IO.In_File, Template);

      while not Text_IO.End_Of_File (File) loop
         declare
            Line : constant String := Text_IO.Get_Line (File);
         begin
            --  Skip what is common to all blocks

            if Strings.Fixed.Index (Line, "section") = 0
              and then Strings.Fixed.Index (Line, "source.thtml") = 0
            then
               Append (Result, Line & ASCII.LF);
            end if;
         end;
      end loop;

      Text_IO.Close (File);

      Templates.Insert (Translations, Templates.Assoc ("SOURCE", Result));
   end Set_Source;

   ----------
   -- Sort --
   ----------

   procedure Sort
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "sort.thtml");
   end Sort;

   -----------
   -- Tasks --
   -----------

   procedure Tasks
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request);
   begin
      if not Context.Exist (Tasks_Key) then
         Context.Set_Value
           (Tasks_Key,
            "Read the documentation" & ASCII.LF
            & "Write a web block" & ASCII.LF);
      end if;

      Set_Source (Translations, "tasks.thtml");
      Templates.Insert
        (Translations,
         Templates.Assoc ("TASK", To_Tag (Context.Get_Value (Tasks_Key))));
   end Tasks;

   ------------
   -- To_Tag --
   ------------

   function To_Tag (Tasks : String) return Templates.Tag is
      Result : Templates.Tag;
      First  : Positive := Tasks'First;
   begin
      for K in Tasks'Range loop
         if Tasks (K) = ASCII.LF then
            Result := Result & Tasks (First .. K - 1);
            First := K + 1;
         end if;
      end loop;

      return Result;
   end To_Tag;

   -------------
   -- Widgets --
   -------------

   procedure Widgets
     (Request      :                 Status.Data;
      Context      : not null access Web_Block.Context.Object;
      Translations : in out          Templates.Translate_Set)
   is
      pragma Unreferenced (Request, Context);
   begin
      Set_Source (Translations, "widgets.thtml");
      Templates.Insert
        (Translations,
         Templates.Assoc
           ("ACTION",
            +"disable" & "enable" & "lock" & "style" & "check" & "clear"
            & "reset"));
   end Widgets;

end Web_Callbacks;
