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
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with GNAT.Command_Line;

with AWS;
with SOAP.WSDL;

with OpenAPI2AWS.JSON;
with OpenAPI2AWS.Parser;
with WSDL2AWS.Generator;

procedure OpenAPI2AWS.Main is

   use Ada;
   use Ada.Exceptions;
   use Ada.Strings.Unbounded;

   use WSDL2AWS;

   Syntax_Error : exception;

   Gen       : Generator.Object;
   Filename  : Unbounded_String;
   Service   : Unbounded_String;
   Endpoint  : Unbounded_String;
   Has_CB    : Boolean := False;
   Has_Main  : Boolean := False;
   Has_Skel  : Boolean := True;
   Has_Spec  : Boolean := False;
   Is_Quiet  : Boolean := False;
   Is_Skip   : Boolean := False;

   procedure Parse_Command_Line;
   --  Parse command line and set options

   procedure Usage;
   --  Display usage string

   ------------------------
   -- Parse_Command_Line --
   ------------------------

   procedure Parse_Command_Line is
      All_Options : Unbounded_String;
   begin
      for K in 1 .. Command_Line.Argument_Count loop
         Append
           (All_Options,
            (if K = 1 then "" else " ") & Command_Line.Argument (K));
      end loop;

      Gen.REST ("openapi2aws", Version);
      Gen.Options (To_String (All_Options));

      loop
         case GNAT.Command_Line.Getopt
           ("cb d e: http2 main: noskel nostub q s: skip spec: types:")
         is
            when ASCII.NUL =>
               exit;

            when 'c' =>
               Gen.Gen_CB;
               Has_CB := True;

            when 'd' =>
               Gen.Disable_Time_Stamp;

            when 'e' =>
               Endpoint := To_Unbounded_String (GNAT.Command_Line.Parameter);

            when 'h' =>
               Gen.HTTP_Version (AWS.HTTPv2);

            when 'm' =>
               Gen.Main (GNAT.Command_Line.Parameter);
               Has_Main := True;

            when 'n' =>
               if GNAT.Command_Line.Full_Switch = "noskel" then
                  Gen.No_Skel;
                  Has_Skel := False;
               else
                  Gen.No_Stub;
               end if;

            when 'q' =>
               Gen.Quiet;
               Is_Quiet := True;

            when 's' =>
               if GNAT.Command_Line.Full_Switch = "spec" then
                  Gen.Specs_From (GNAT.Command_Line.Parameter);
                  Has_Spec := True;

               elsif GNAT.Command_Line.Full_Switch = "skip" then
                  Is_Skip := True;

               else
                  Service :=
                    To_Unbounded_String (GNAT.Command_Line.Parameter);
               end if;

            when 't' =>
               Gen.Types_From (GNAT.Command_Line.Parameter);
               Has_Spec := True;

            when others =>
               raise Program_Error;
         end case;
      end loop;

      Filename := To_Unbounded_String (GNAT.Command_Line.Get_Argument);

      if Filename = Null_Unbounded_String then
         raise Syntax_Error with "file name missing";

      elsif GNAT.Command_Line.Get_Argument /= "" then
         raise Syntax_Error with "only one file name allowed";

      elsif Has_CB and then not Has_Spec then
         raise Syntax_Error
           with "callback can't be generated if no Ada spec specified";

      elsif Has_CB and then not Has_Skel then
         raise Syntax_Error
           with "callback can't be generated if skeleton not generated";

      elsif Has_Main and then not Has_CB then
         raise Syntax_Error
           with "server main can't be generated if callback not generated";
      end if;

   exception
      when GNAT.Command_Line.Invalid_Switch =>
         raise Syntax_Error
           with "invalid switch " & GNAT.Command_Line.Full_Switch;

      when GNAT.Command_Line.Invalid_Parameter =>
         raise Syntax_Error
           with "parameter missed for " & GNAT.Command_Line.Full_Switch;
   end Parse_Command_Line;

   -----------
   -- Usage --
   -----------

   procedure Usage is
      use Text_IO;
   begin
      Put_Line ("openapi2aws REST Generator v" & Version);
      New_Line;
      Put_Line ("Usage: openapi2aws [options] <file>");
      Put_Line ("   -cb          Generate the callback with the routes");
      Put_Line ("   -d           no date/time stamp in generated sources");
      Put_Line ("   -e URL       Address (URL) of the server");
      Put_Line ("   -http2       Use HTTP/2 protocol");
      Put_Line ("   -main file   Generate the server's main procedure");
      Put_Line ("   -noskel      Do not create the server units");
      Put_Line ("   -nostub      Do not create the client units");
      Put_Line ("   -q           Quiet mode");
      Put_Line ("   -s name      Service name (default document title)");
      Put_Line ("   -skip        Ignore the operations not supported");
      Put_Line ("   -spec  spec  Use procs/types from Ada spec");
      Put_Line ("   -types spec  Use types from Ada spec");
      New_Line;
   end Usage;

begin
   Parse_Command_Line;

   Parser.Parse
     (Gen, To_String (Filename),
      Service  => To_String (Service),
      Endpoint => To_String (Endpoint),
      Ada_Spec => Has_Spec,
      Skip     => Is_Skip,
      Quiet    => Is_Quiet);

exception
   when E : Syntax_Error =>
      Usage;
      Text_IO.Put_Line ("Error: " & Exception_Message (E));
      Command_Line.Set_Exit_Status (Command_Line.Failure);

   when E : Parser.OpenAPI_Error | JSON.Error | SOAP.WSDL.WSDL_Error =>
      Text_IO.Put_Line ("Error: " & Exception_Message (E));
      Command_Line.Set_Exit_Status (Command_Line.Failure);

   when E : others =>
      Text_IO.Put_Line
        ("Unexpected bug in openapi2aws v" & Version & ", please report.");
      Text_IO.Put_Line (Exception_Information (E));
      Command_Line.Set_Exit_Status (Command_Line.Failure);
end OpenAPI2AWS.Main;
