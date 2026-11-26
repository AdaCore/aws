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
--  Check that the Last-Modified header of a file answer is the modification
--  time of the file in GMT, as any HTTP-date (RFC 9110 5.6.7), and that it
--  can be used in a If-Modified-Since header. This is checked with HTTP/1.1
--  and HTTP/2.

with Ada.Calendar.Formatting;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

procedure Last_Modified_GMT is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Run (Protocol : HTTP_Protocol);
   --  Get the file with the given protocol

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      return Response.File (MIME.Text_Plain, "data.txt");
   end CB;

   ---------
   -- Run --
   ---------

   procedure Run (Protocol : HTTP_Protocol) is
      use Ada.Calendar;

      Connection : Client.HTTP_Connection;
      Result     : Response.Data;
      List       : Client.Header_List;

      Expected   : constant String :=
                     Formatting.Image
                       (Directories.Modification_Time ("data.txt"),
                        Time_Zone => 0);
      --  The file modification time in GMT: YYYY-MM-DD HH:MM:SS
   begin
      Put_Line (if Protocol = HTTPv1 then "HTTP/1.1" else "HTTP/2");

      Client.Create
        (Connection,
         AWS.Server.Status.Local_URL (HTTP),
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => Protocol);

      Client.Get (Connection, Result, "/data.txt");

      declare
         Last_Modified : constant String :=
                           Response.Header
                             (Result, Messages.Last_Modified_Token);
         T             : constant Time := Messages.To_Time (Last_Modified);
         --  T has the date components of the HTTP-date
      begin
         Put_Line
           ("   Last-Modified is the file time in GMT: "
            & Boolean'Image
                (Formatting.Image
                   (Formatting.Time_Of
                      (Year (T), Month (T), Day (T), Seconds (T),
                       Time_Zone => 0)) = Expected));

         List.Add (Messages.If_Modified_Since_Token, Last_Modified);
         Client.Get (Connection, Result, "/data.txt", Headers => List);

         Put_Line
           ("   If-Modified-Since with the Last-Modified value: "
            & Messages.Image (Response.Status_Code (Result)));
      end;

      Client.Close (Connection);
   end Run;

   File : Stream_IO.File_Type;

begin
   Stream_IO.Create (File, Stream_IO.Out_File, "data.txt");
   String'Write (Stream_IO.Stream (File), "some content");
   Stream_IO.Close (File);

   Config.Set.Server_Name (CNF, "Last-Modified GMT");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Run (HTTPv1);
   Run (HTTPv2);

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end Last_Modified_GMT;
