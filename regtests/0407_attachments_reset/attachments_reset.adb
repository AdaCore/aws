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

--  Check AWS.Attachments.Reset with Delete_Files set to True on a list with
--  a file attachment, an attachment in memory and alternative parts. Only
--  the files used as content must be deleted, an attachment in memory named
--  like an existing file must not delete this file.

with Ada.Directories;
with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Attachments;

procedure Attachments_Reset is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   procedure Create (Filename : String);
   --  Create a small file

   procedure Exists (Filename : String);
   --  Output whether Filename exists

   ------------
   -- Create --
   ------------

   procedure Create (Filename : String) is
      F : File_Type;
   begin
      Create (F, Out_File, Filename);
      Put_Line (F, "content of " & Filename);
      Close (F);
   end Create;

   ------------
   -- Exists --
   ------------

   procedure Exists (Filename : String) is
   begin
      Put_Line
        (Filename & " exists: " & Directories.Exists (Filename)'Image);
   end Exists;

   List  : Attachments.List;
   Parts : Attachments.Alternatives;

begin
   Create ("att-file.txt");
   Create ("alt-file.txt");
   Create ("keep.txt");

   --  A file attachment

   Attachments.Add (List, Filename => "att-file.txt", Content_Id => "id1");

   --  An attachment in memory, named like an existing file

   Attachments.Add
     (List, Name => "keep.txt",
      Data => Attachments.Value ("in memory", Name => "keep.txt"));

   --  Alternative parts, a file and a content in memory

   Attachments.Add (Parts, Attachments.File ("alt-file.txt"));
   Attachments.Add
     (Parts, Attachments.Value ("in memory", Name => "keep.txt"));
   Attachments.Add (List, Parts);

   Put_Line ("attachments:" & Attachments.Count (List)'Image);

   Attachments.Reset (List, Delete_Files => True);

   Put_Line ("attachments after reset:" & Attachments.Count (List)'Image);

   Exists ("att-file.txt");
   Exists ("alt-file.txt");
   Exists ("keep.txt");

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Name (E));
      Exists ("att-file.txt");
      Exists ("alt-file.txt");
      Exists ("keep.txt");
end Attachments_Reset;
