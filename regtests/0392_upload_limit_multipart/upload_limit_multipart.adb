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
--  General Public License for more details.                               --
--                                                                          --
--  You should have  received a copy of the GNU General Public License and  --
--  the GNU Runtime Library Exception for more details.  See the file       --
--  COPYING3.  If not, go                                                 --
--  to http://www.gnu.org/licenses for more details.                        --
--                                                                          --
--  You should have received a copy of the GNU General Public License     --
--  along with this program;                                               --
--  if not, go                                                             --
--  to http://www.gnu.org/licenses for more details.                        --
------------------------------------------------------------------------------

--  Check that Upload_Size_Limit is enforced for multipart requests which do
--  not provide a Content-Length. In that case the request size can only be
--  discovered while the multipart message is being parsed so both the file
--  data written on disk and the form data values buffered in memory must be
--  accounted for.

with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net;
with AWS.Net.Buffered;
with AWS.Parameters;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure Upload_Limit_Multipart is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   type Case_Type is (Content_Length, No_Content_Length);

   CR_LF : constant String := ASCII.CR & ASCII.LF;

   Boundary : constant String := "AWS-Upload-Limit-Boundary";

   Start_Boundary : constant String := "--" & Boundary;
   End_Boundary   : constant String := Start_Boundary & "--";

   Filler : constant String := "0123456789ABCDEF0123456789ABCDEF";

   HTTP : Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   ---------
   -- CB --
   ---------

   function CB (Request : Status.Data) return Response.Data is
      P_List : constant Parameters.List := Status.Parameters (Request);

   begin
      --  The uploaded file is still present when the callback is called and
      --  its name on the server side is prefixed with a unique identifier so
      --  only its size is reported.

      Put_Line ("  field1=" & Status.Parameter (Request, "field1"));
      Put_Line
        ("  file size="
           & Ada.Directories.File_Size'Image
               (Ada.Directories.Size (Parameters.Get (P_List, "filename", 1))));

      return Response.Build (Content_Type => MIME.Text_HTML,
                             Message_Body => "call ok");

   exception
      when E : others =>
         Put_Line ("  unexpected " & Ada.Exceptions.Exception_Name (E));
         return Response.Build (Content_Type => MIME.Text_HTML,
                                Message_Body => "unexpected");
   end CB;

   ----------------
   -- Small_Multi --
   ----------------

   function Small_Multi return String is
      R : Unbounded_String;
   begin
      Append (R, Start_Boundary & CR_LF);
      Append (R, "Content-Disposition: form-data; name=""field1""" & CR_LF);
      Append (R, CR_LF);
      Append (R, "value1" & CR_LF);
      Append (R, Start_Boundary & CR_LF);
      Append (R, "Content-Disposition: form-data; name=""filename"";"
                & " filename=""data.txt""" & CR_LF);
      Append (R, "Content-Type: application/octet-stream" & CR_LF);
      Append (R, CR_LF);
      Append (R, Filler & CR_LF);
      Append (R, End_Boundary & CR_LF);

      return To_String (R);
   end Small_Multi;

   --------------
   -- Big_Multi --
   --------------

   function Big_Multi (File_Part : Boolean) return String is
      R : Unbounded_String;
   begin
      Append (R, Start_Boundary & CR_LF);
      Append (R, "Content-Disposition: form-data; name=""field1""" & CR_LF);
      Append (R, CR_LF);

      if File_Part then
         --  A file part which does not fit in the upload size limit

         Append (R, "value1" & CR_LF);
         Append (R, Start_Boundary & CR_LF);
         Append (R, "Content-Disposition: form-data; name=""filename"";"
                   & " filename=""data.txt""" & CR_LF);
         Append (R, "Content-Type: application/octet-stream" & CR_LF);
         Append (R, CR_LF);

         for J in 1 .. 100 loop
            Append (R, Filler);
         end loop;

         Append (R, CR_LF);

      else
         --  A field value which does not fit in the upload size limit, no
         --  file part is present at all.

         for J in 1 .. 100 loop
            Append (R, Filler & CR_LF);
         end loop;

      end if;

      Append (R, End_Boundary & CR_LF);

      return To_String (R);
   end Big_Multi;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request
     (Title : String; Framing : Case_Type; Msg : String)
   is

      S : Net.Socket_Type'Class := Net.Socket (False);

   begin
      S.Connect
        (Net.Localhost (Server.Status.Is_IPv6 (HTTP)),
         Server.Status.Port (HTTP));

      Net.Buffered.Put_Line (S, "POST /upload HTTP/1.1");
      Net.Buffered.Put_Line
        (S,
         "Host: 127.0.0.1:"
           & Utils.Image (Natural (Server.Status.Port (HTTP))));

      if Framing = Content_Length then
         Net.Buffered.Put_Line
           (S, "Content-Length: " & Utils.Image (Natural (Msg'Length)));

      else
         --  The size of the request is not known in advance, the multipart
         --  message is sent as a single chunk.

         Net.Buffered.Put_Line (S, "Transfer-Encoding: chunked");
      end if;

      Net.Buffered.Put_Line
        (S, "Content-Type: multipart/form-data; boundary=" & Boundary);
      Net.Buffered.New_Line (S);

      if Framing = Content_Length then
         Net.Buffered.Put (S, Msg);

      else
         Net.Buffered.Put_Line (S, Utils.Image (Natural (Msg'Length)));
         Net.Buffered.Put (S, Msg);
         Net.Buffered.New_Line (S);
         Net.Buffered.Put_Line (S, "0");
         Net.Buffered.New_Line (S);
      end if;

      Net.Buffered.Flush (S);

      declare
         Status_Line : constant String := Net.Buffered.Get_Line (S);
         Length      : Natural := 0;
      begin
         Put_Line (Title & ": " & Status_Line);

         --  For an error, also output the message body sent by the server

         if Status_Line /= "HTTP/1.1 200 OK" then
            loop
               declare
                  Line : constant String := Net.Buffered.Get_Line (S);
                  CL   : constant String := "Content-Length: ";
               begin
                  exit when Line = "";

                  if Line'Length > CL'Length
                    and then Line (Line'First .. Line'First + CL'Length - 1)
                             = CL
                  then
                     Length := Natural'Value
                       (Line (Line'First + CL'Length .. Line'Last));
                  end if;
               end;
            end loop;

            declare
               Message : String (1 .. Length);
            begin
               for C of Message loop
                  C := Net.Buffered.Get_Char (S);
               end loop;

               Put_Line ("   " & Message);
            end;
         end if;
      end;

      Net.Shutdown (S);

   exception
      when E : others =>
         Put_Line (Title & ": no answer ("
                   & Ada.Exceptions.Exception_Name (E) & ")");
   end Send_Request;

begin
   Config.Set.Server_Name (CNF, "Upload limit multipart");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Directory (CNF, "./");
   Config.Set.Upload_Size_Limit (CNF, 1024);

   Server.Start (Web_Server => HTTP,
                 Callback   => CB'Unrestricted_Access,
                 Config     => CNF);

   --  A regular multipart upload must not be impacted by the new accounting

   Send_Request ("small, content-length", Content_Length, Small_Multi);

   --  Same message sent without Content-Length

   Send_Request ("small, no length    ", No_Content_Length, Small_Multi);

   --  Messages which do not fit in the upload size limit

   Send_Request ("large file, no length", No_Content_Length,
                 Big_Multi (File_Part => True));

   Send_Request ("large field, no length", No_Content_Length,
                 Big_Multi (File_Part => False));

   Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Ada.Exceptions.Exception_Information (E));
      Server.Shutdown (HTTP);
end Upload_Limit_Multipart;