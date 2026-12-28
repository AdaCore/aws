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

--  Check that the file created by the server for a multipart file upload is
--  removed when the upload cannot be completed, here because the client
--  closes the connection in the middle of the file data.

with Ada.Directories;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

procedure Upload_Disconnect is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   Dir      : constant String := "uploads";
   Boundary : constant String := "aws_test_boundary";

   HTTP : Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;
   Sock : Net.Socket_Access;

   function Files return Natural;
   --  Returns the number of files in the upload directory

   function Wait_For (Count : Natural) return Boolean;
   --  Wait (at most 10 seconds) for Count files in the upload directory,
   --  returns True if reached. The server can remove a file while the
   --  directory is being read, in this case Ada.Directories can raise
   --  Name_Error or Use_Error and the directory is read again.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      Put_Line ("   callback " & AWS.Status.URI (Request));
      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   -----------
   -- Files --
   -----------

   function Files return Natural is
      use Ada.Directories;
      Search : Search_Type;
      Item   : Directory_Entry_Type;
      Result : Natural := 0;
   begin
      Start_Search
        (Search, Dir, "*", [Ordinary_File => True, others => False]);

      while More_Entries (Search) loop
         Get_Next_Entry (Search, Item);
         Result := Result + 1;
      end loop;

      End_Search (Search);
      return Result;
   end Files;

   --------------
   -- Wait_For --
   --------------

   function Wait_For (Count : Natural) return Boolean is
   begin
      for K in 1 .. 100 loop
         begin
            if Files = Count then
               return True;
            end if;
         exception
            when Directories.Name_Error | Directories.Use_Error =>
               null;
         end;

         delay 0.1;
      end loop;

      return False;
   end Wait_For;

   Part_Header : constant String :=
                   "--" & Boundary & ASCII.CR & ASCII.LF
                   & "Content-Disposition: form-data; name=""file"";"
                   & " filename=""data.txt""" & ASCII.CR & ASCII.LF
                   & "Content-Type: text/plain" & ASCII.CR & ASCII.LF
                   & ASCII.CR & ASCII.LF;

begin
   if not Directories.Exists (Dir) then
      Directories.Create_Directory (Dir);
   end if;

   Config.Set.Server_Name (CNF, "Upload disconnect");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Directory (CNF, Dir & "/");

   Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Put_Line ("multipart upload interrupted by the client");

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));

   --  Announce a large body and send only the beginning of the file data

   Net.Buffered.Put_Line (Sock.all, "POST /upload HTTP/1.1");
   Net.Buffered.Put_Line (Sock.all, "Host: localhost");
   Net.Buffered.Put_Line
     (Sock.all,
      "Content-Type: multipart/form-data; boundary=" & Boundary);
   Net.Buffered.Put_Line (Sock.all, "Content-Length: 1000000");
   Net.Buffered.New_Line (Sock.all);
   Net.Buffered.Put (Sock.all, Part_Header);
   Net.Buffered.Put (Sock.all, Strings.Fixed."*" (50_000, 'x'));
   Net.Buffered.Flush (Sock.all);

   Put_Line ("   partial file created: " & Boolean'Image (Wait_For (1)));

   Net.Shutdown (Sock.all);
   Net.Free (Sock);

   Put_Line ("   partial file removed: " & Boolean'Image (Wait_For (0)));

   Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      Server.Shutdown (HTTP);
end Upload_Disconnect;
