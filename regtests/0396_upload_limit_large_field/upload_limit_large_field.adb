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

--  Check that a multipart part containing form parameters (Content-Type set
--  to application/x-www-form-urlencoded) larger than the input line size
--  limit is reported as an upload size limit error (413) when the upload
--  size limit is below the input line size limit, and as a bad request (400)
--  when the upload size limit is above it.
--
--  The message is sent without Content-Length so the size is only known
--  while reading the field.

with Ada.Exceptions;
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

procedure Upload_Limit_Large_Field is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   CR_LF : constant String := ASCII.CR & ASCII.LF;

   Boundary : constant String := "AWS-Upload-Limit-Boundary";

   Field_Size : constant := 40_000;
   --  Above the input line size limit (16#4000#)

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      Put_Line ("   callback called");
      return Response.Build (MIME.Text_HTML, "call ok");
   end CB;

   -------------
   -- Message --
   -------------

   function Message return String is
      R : Unbounded_String;
   begin
      Append (R, "--" & Boundary & CR_LF);
      Append (R, "Content-Disposition: form-data; name=""form""" & CR_LF);
      Append (R, "Content-Type: " & MIME.Application_Form_Data & CR_LF);
      Append (R, CR_LF);
      Append (R, "field1=");
      Append (R, Field_Size * 'x');
      Append (R, CR_LF);
      Append (R, "--" & Boundary & "--" & CR_LF);
      return To_String (R);
   end Message;

   ----------
   -- Test --
   ----------

   procedure Test (Upload_Size_Limit : Positive) is
      HTTP : Server.HTTP;
      CNF  : Config.Object := Config.Get_Current;
      Msg  : constant String := Message;
      S    : Net.Socket_Type'Class := Net.Socket (False);
   begin
      Put_Line ("upload size limit" & Upload_Size_Limit'Image);

      Config.Set.Server_Name (CNF, "Upload limit large field");
      Config.Set.Server_Host (CNF, "localhost");
      Config.Set.Server_Port (CNF, 0);
      Config.Set.Upload_Directory (CNF, "./");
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

      declare
         Status_Line : constant String := Net.Buffered.Get_Line (S);
         Length      : Natural := 0;
      begin
         Put_Line ("   " & Status_Line);

         --  For an upload size limit error, also output the message body.
         --  The body of the 400 answer is not output as it contains the size
         --  of the data buffered which depends on the socket reads.

         if Status_Line = "HTTP/1.1 413 Request Entity Too Large" then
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
               Body_Message : String (1 .. Length);
            begin
               for C of Body_Message loop
                  C := Net.Buffered.Get_Char (S);
               end loop;

               Put_Line ("   " & Body_Message);
            end;
         end if;
      end;

      Net.Shutdown (S);
      Server.Shutdown (HTTP);

   exception
      when E : others =>
         Put_Line ("   error: " & Exceptions.Exception_Name (E));
         Net.Shutdown (S);
         Server.Shutdown (HTTP);
   end Test;

begin
   --  Upload size limit below the input line size limit

   Test (Upload_Size_Limit => 1_024);

   --  Upload size limit above the input line size limit, the field is still
   --  too long for the input line size limit.

   Test (Upload_Size_Limit => 100_000);
end Upload_Limit_Large_Field;
