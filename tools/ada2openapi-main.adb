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

with Ada.Command_Line;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with GNAT.Command_Line;

with AWS.Utils;

with Ada2OpenAPI.Writer;
with Ada2WSDL.Options;
with Ada2WSDL.Parser;

procedure Ada2OpenAPI.Main is

   use Ada;
   use Ada.Exceptions;
   use Ada.Strings.Unbounded;

   package Options renames Ada2WSDL.Options;
   --  The options of the parser

   Server      : Unbounded_String;
   API_Version : Unbounded_String := To_Unbounded_String ("1.0.0");
   Output      : Unbounded_String;
   Overwrite   : Boolean := False;

   procedure Usage;
   --  Display usage string

   procedure Parse_Command_Line;
   --  Parse command line and set options

   ------------------------
   -- Parse_Command_Line --
   ------------------------

   procedure Parse_Command_Line is

      procedure Raise_Error (Message : String) with No_Return;
      --  Display message with the usage and raise Parameter_Error

      -----------------
      -- Raise_Error --
      -----------------

      procedure Raise_Error (Message : String) is
      begin
         Text_IO.Put_Line (Text_IO.Standard_Error, "ada2openapi: " & Message);
         Usage;
         raise Parameter_Error;
      end Raise_Error;

   begin
      loop
         case GNAT.Command_Line.Getopt
           ("a: api-version: f noenum o: P: q s: v")
         is
            when ASCII.NUL =>
               exit;

            when 'a' =>
               if GNAT.Command_Line.Full_Switch = "a" then
                  Server :=
                    To_Unbounded_String (GNAT.Command_Line.Parameter);
               else
                  API_Version :=
                    To_Unbounded_String (GNAT.Command_Line.Parameter);
               end if;

            when 'f' =>
               Overwrite := True;

            when 'n' =>
               Options.Enum_To_String := True;

            when 'o' =>
               Output := To_Unbounded_String (GNAT.Command_Line.Parameter);

            when 'P' =>
               Options.Project_Filename :=
                 To_Unbounded_String (GNAT.Command_Line.Parameter);

            when 'q' =>
               Options.Quiet := True;

            when 's' =>
               Options.WS_Name :=
                 To_Unbounded_String (GNAT.Command_Line.Parameter);

            when 'v' =>
               Options.Verbose := True;
               Text_IO.New_Line;
               Text_IO.Put_Line ("ada2openapi v" & Version);

            when others =>
               Usage;
               raise Parameter_Error;
         end case;
      end loop;

      Options.File_Name :=
        To_Unbounded_String (GNAT.Command_Line.Get_Argument);

      if Options.File_Name = Null_Unbounded_String then
         Raise_Error ("file name missing");
      end if;

      if GNAT.Command_Line.Get_Argument /= "" then
         Raise_Error ("only one file name allowed");
      end if;

      if Output = Null_Unbounded_String then
         Output :=
           To_Unbounded_String
             (Directories.Base_Name (To_String (Options.File_Name))
              & ".json");
      end if;

   exception
      when GNAT.Command_Line.Invalid_Switch =>
         Raise_Error ("invalid switch : " & GNAT.Command_Line.Full_Switch);

      when GNAT.Command_Line.Invalid_Parameter =>
         Raise_Error
           ("parameter missed for : " & GNAT.Command_Line.Full_Switch);
   end Parse_Command_Line;

   -----------
   -- Usage --
   -----------

   procedure Usage is
      use Text_IO;

      Current_Output : constant File_Access := Text_IO.Current_Output;
   begin
      Set_Output (Standard_Error);

      New_Line;
      Put_Line ("Usage: ada2openapi [opts] filename");
      New_Line;
      Put_Line ("ada2openapi options:");
      New_Line;
      Put_Line ("  -a url            Address (URL) of the server");
      Put_Line ("  -api-version ver  Version of the API (default 1.0.0)");
      Put_Line ("  -f                Replace an existing document");
      Put_Line ("  -noenum           Map Ada enumeration to string");
      Put_Line ("  -o file           Output file, <filename>.json by default");
      Put_Line ("  -P proj           A project file to use for the spec");
      Put_Line ("  -q                Quiet mode");
      Put_Line ("  -s name           Service name (default package name)");
      Put_Line ("  -v                Verbose mode - output the version");

      Set_Output (Current_Output.all);
   end Usage;

begin
   Parse_Command_Line;

   if AWS.Utils.Is_Regular_File (To_String (Output))
     and then not Overwrite
   then
      Text_IO.Put_Line
        (Text_IO.Standard_Error,
         To_String (Output) & " already exists, use -f option to replace.");
      raise Parameter_Error;
   end if;

   Ada2WSDL.Parser.Start;

   Writer.Write
     (Filename    => To_String (Output),
      Server      => To_String (Server),
      API_Version => To_String (API_Version));

   if not Options.Quiet then
      Text_IO.New_Line;
      Text_IO.Put_Line
        ("OpenAPI document " & To_String (Output)
         & " is created for " & To_String (Options.File_Name) & '.');
   end if;

exception
   when Ada2WSDL.Fatal_Error | Parameter_Error =>
      --  Everything has already been reported
      Command_Line.Set_Exit_Status (Command_Line.Failure);

   when E : Ada2WSDL.Spec_Error =>
      Text_IO.New_Line;
      Text_IO.Put_Line ("ada2openapi: " & Exception_Message (E));
      Command_Line.Set_Exit_Status (Command_Line.Failure);

   when E : others =>
      Text_IO.Put_Line
        (Text_IO.Standard_Error,
         "Unexpected bug in ada2openapi v" & Version & ", please report.");
      Text_IO.Put_Line (Text_IO.Standard_Error, Exception_Information (E));
      Command_Line.Set_Exit_Status (Command_Line.Failure);
end Ada2OpenAPI.Main;
