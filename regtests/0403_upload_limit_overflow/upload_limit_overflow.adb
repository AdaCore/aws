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

--  Check the upload size limit when a line read from a multipart message is
--  longer than the input line size limit. The number of bytes read when the
--  line is found too long must be accounted for the upload size limit: if
--  above, the server answers with 413 and the files created for the parts
--  already received are deleted. Otherwise this is a too long line (400).
--
--  The message is sent without Content-Length so the size is only known
--  while reading it.

with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure Upload_Limit_Overflow is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   CR_LF : constant String := ASCII.CR & ASCII.LF;

   Boundary : constant String := "AWS-Upload-Limit-Boundary";

   Upload_Dir : constant String := "upload/";

   type Part_Kind is (Long_Part_Header, Long_Form_Part);

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      Put_Line ("   callback called");
      return Response.Build (MIME.Text_HTML, "call ok");
   end CB;

   -------------------
   -- Count_Uploads --
   -------------------

   function Count_Uploads return Natural is
      use Ada.Directories;
      Search : Search_Type;
      Item   : Directory_Entry_Type;
      Count  : Natural := 0;
   begin
      Start_Search
        (Search, Upload_Dir, "*", [Ordinary_File => True, others => False]);

      while More_Entries (Search) loop
         Get_Next_Entry (Search, Item);
         Count := Count + 1;
      end loop;

      End_Search (Search);
      return Count;
   end Count_Uploads;

   -------------
   -- Message --
   -------------

   function Message (Kind : Part_Kind) return String is
      R : Unbounded_String;
   begin
      --  A file part, stored by the server into the upload directory

      Append (R, "--" & Boundary & CR_LF);
      Append (R, "Content-Disposition: form-data; name=""file"";"
                 & " filename=""data.txt""" & CR_LF);
      Append (R, "Content-Type: application/octet-stream" & CR_LF);
      Append (R, CR_LF);
      Append (R, "0123456789ABCDEF0123456789ABCDEF" & CR_LF);
      Append (R, "--" & Boundary & CR_LF);

      case Kind is
         when Long_Part_Header =>
            --  A part header line longer than the input line size limit

            Append (R, "Content-Disposition: form-data; name=""");
            Append (R, Strings.Fixed."*" (40_000, 'n'));
            Append (R, """" & CR_LF);
            Append (R, CR_LF);
            Append (R, "value" & CR_LF);

         when Long_Form_Part =>
            --  A part containing form parameters longer than the input line
            --  size limit.

            Append (R, "Content-Disposition: form-data; name=""form""" & CR_LF);
            Append (R, "Content-Type: " & MIME.Application_Form_Data & CR_LF);
            Append (R, CR_LF);
            Append (R, "field=" & Strings.Fixed."*" (40_000, 'x') & CR_LF);
      end case;

      Append (R, "--" & Boundary & "--" & CR_LF);
      return To_String (R);
   end Message;

   ----------
   -- Test --
   ----------

   procedure Test
     (Label             : String;
      Kind              : Part_Kind;
      Upload_Size_Limit : Positive;
      Check_Files       : Boolean)
   is
      HTTP : Server.HTTP;
      CNF  : Config.Object := Config.Get_Current;
      Msg  : constant String := Message (Kind);
      S    : Net.Socket_Type'Class := Net.Socket (False);
   begin
      Put_Line (Label);

      Config.Set.Server_Name (CNF, "Upload limit overflow");
      Config.Set.Server_Host (CNF, "localhost");
      Config.Set.Server_Port (CNF, 0);
      Config.Set.Upload_Directory (CNF, Upload_Dir);
      Config.Set.Upload_Size_Limit (CNF, Upload_Size_Limit);

      Server.Start (HTTP, CB'Unrestricted_Access, CNF);

      S.Connect
        (Net.Localhost (Server.Status.Is_IPv6 (HTTP)),
         Server.Status.Port (HTTP));

      Net.Buffered.Put_Line (S, "POST /upload HTTP/1.1");
      Net.Buffered.Put_Line
        (S,
         "Host: 127.0.0.1:"
         & Utils.Image (Natural (Server.Status.Port (HTTP))));
      Net.Buffered.Put_Line (S, "Transfer-Encoding: chunked");
      Net.Buffered.Put_Line
        (S, "Content-Type: multipart/form-data; boundary=" & Boundary);
      Net.Buffered.New_Line (S);

      --  The message is sent as a single chunk

      Net.Buffered.Put_Line (S, Utils.Hex (Msg'Length));
      Net.Buffered.Put (S, Msg);
      Net.Buffered.New_Line (S);
      Net.Buffered.Put_Line (S, "0");
      Net.Buffered.New_Line (S);
      Net.Buffered.Flush (S);

      --  The number of bytes read when the line is found too long depends on
      --  the socket reads, so only the status line is output.

      Put_Line ("   " & Net.Buffered.Get_Line (S));

      Net.Shutdown (S);
      Server.Shutdown (HTTP);

      if Check_Files then
         Put_Line ("   files left in upload directory:" & Count_Uploads'Image);
      end if;

   exception
      when E : others =>
         Put_Line ("   error: " & Exceptions.Exception_Name (E));
         Net.Shutdown (S);
         Server.Shutdown (HTTP);
   end Test;

begin
   Ada.Directories.Create_Path (Upload_Dir);

   --  Upload size limit below the input line size limit (16_384)

   Test ("part header line too long, upload limit below input limit",
         Long_Part_Header, 1_024, Check_Files => True);

   --  Upload size limit above the input line size limit, but below the bytes
   --  read when the line is found too long: the bytes are read by blocks of
   --  4_096, so more than 16_384 + 4_096.

   Test ("form part too long, upload limit just above input limit",
         Long_Form_Part, 18_000, Check_Files => True);

   --  Upload size limit well above the input line size limit, this is a too
   --  long line.

   Test ("part header line too long, upload limit above input limit",
         Long_Part_Header, 100_000, Check_Files => False);
end Upload_Limit_Overflow;
