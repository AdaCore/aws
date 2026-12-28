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
--  Check the conditional requests (RFC 9110 13) with HTTP/1.1 and HTTP/2:
--
--  - If-None-Match uses the weak comparison of the entity-tags and "*"
--    matches any representation. A GET or HEAD request whose condition is
--    false is answered with a 304 status which must keep the ETag,
--    Cache-Control and Vary headers (RFC 9110 15.4.5);
--  - If-Match uses the strong comparison, a GET or HEAD request whose
--    condition is false is answered with a 412 status;
--  - the preconditions of the other methods are not evaluated by the server
--    after the callback has been called, as the method has been performed;
--  - If-Modified-Since is only used for a GET or HEAD request without
--    If-None-Match (RFC 9110 13.1.3);
--  - a 304 answer has no Content-Length header (RFC 9110 8.6).

with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;

procedure Conditional_Requests is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type Messages.Status_Code;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Kept_Headers : constant array (1 .. 4) of Unbounded_String :=
                    [To_Unbounded_String (Messages.ETag_Token),
                     To_Unbounded_String (Messages.Cache_Control_Token),
                     To_Unbounded_String (Messages.Vary_Token),
                     To_Unbounded_String (Messages.Content_Length_Token)];
   --  The headers output for a 304 answer

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Run (Protocol : HTTP_Protocol);
   --  Run the requests with the given protocol

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      if AWS.Status.URI (Request) = "/file" then
         return Response.File (MIME.Text_Plain, "data.txt");

      else
         return R : Response.Data :=
           Response.Build (MIME.Text_Plain, "content")
         do
            Response.Set.Add_Header (R, Messages.ETag_Token, """v1""");
            Response.Set.Add_Header
              (R, Messages.Cache_Control_Token, "max-age=60");
            Response.Set.Add_Header (R, Messages.Vary_Token, "Accept");
         end return;
      end if;
   end CB;

   ---------
   -- Run --
   ---------

   procedure Run (Protocol : HTTP_Protocol) is

      Connection : Client.HTTP_Connection;

      procedure Request
        (Label  : String;
         URI    : String;
         Name   : String;
         Value  : String;
         Method : String := "GET";
         Name_2 : String := "";
         Value_2 : String := "");
      --  Send a request with the given header and output the answer

      -------------
      -- Request --
      -------------

      procedure Request
        (Label   : String;
         URI     : String;
         Name    : String;
         Value   : String;
         Method  : String := "GET";
         Name_2  : String := "";
         Value_2 : String := "")
      is
         List   : Client.Header_List;
         Result : Response.Data;
      begin
         List.Add (Name, Value);

         if Name_2 /= "" then
            List.Add (Name_2, Value_2);
         end if;

         if Method = "HEAD" then
            Client.Head (Connection, Result, URI, Headers => List);
         elsif Method = "POST" then
            Client.Post
              (Connection, Result, "data", MIME.Text_Plain, URI,
               Headers => List);
         else
            Client.Get (Connection, Result, URI, Headers => List);
         end if;

         Put ("   " & Label & ": "
              & Messages.Image (Response.Status_Code (Result)));

         if Response.Status_Code (Result) = Messages.S304 then
            for H of Kept_Headers loop
               declare
                  N : constant String := To_String (H);
               begin
                  if Response.Has_Header (Result, N) then
                     Put (" [" & N & ": " & Response.Header (Result, N) & "]");
                  end if;
               end;
            end loop;
         end if;

         if String'(Response.Message_Body (Result)) /= "" then
            Put (" """ & Response.Message_Body (Result) & '"');
         end if;

         New_Line;
      end Request;

      Last_Modified : Unbounded_String;

   begin
      Put_Line (if Protocol = HTTPv1 then "HTTP/1.1" else "HTTP/2");

      Client.Create
        (Connection,
         AWS.Server.Status.Local_URL (HTTP),
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => Protocol);

      Put_Line ("  /etag");

      Request ("If-None-Match same", "/etag", "If-None-Match", """v1""");
      Request ("If-None-Match other", "/etag", "If-None-Match", """v2""");
      Request
        ("If-None-Match list", "/etag", "If-None-Match", """v2"", ""v1""");
      Request ("If-None-Match any", "/etag", "If-None-Match", "*");
      Request ("If-None-Match weak", "/etag", "If-None-Match", "W/""v1""");
      Request
        ("If-None-Match HEAD", "/etag", "If-None-Match", """v1""",
         Method => "HEAD");
      Request
        ("If-None-Match POST", "/etag", "If-None-Match", """v1""",
         Method => "POST");
      Request ("If-Match same", "/etag", "If-Match", """v1""");
      Request ("If-Match other", "/etag", "If-Match", """v2""");
      Request ("If-Match weak", "/etag", "If-Match", "W/""v1""");
      Request ("If-Match any", "/etag", "If-Match", "*");
      Request
        ("If-Match POST", "/etag", "If-Match", """v2""", Method => "POST");

      Put_Line ("  /file");

      declare
         Result : Response.Data;
      begin
         Client.Get (Connection, Result, "/file");
         Last_Modified := To_Unbounded_String
           (Response.Header (Result, Messages.Last_Modified_Token));
      end;

      Request
        ("If-Modified-Since last modification", "/file",
         "If-Modified-Since", To_String (Last_Modified));
      Request
        ("If-Modified-Since earlier date", "/file",
         "If-Modified-Since", "Sat, 01 Jan 2000 00:00:00 GMT");
      Request
        ("If-Modified-Since with If-None-Match", "/file",
         "If-Modified-Since", To_String (Last_Modified),
         Name_2 => "If-None-Match", Value_2 => """x""");
      Request
        ("If-Modified-Since HEAD", "/file",
         "If-Modified-Since", To_String (Last_Modified), Method => "HEAD");
      Request
        ("If-Modified-Since POST", "/file",
         "If-Modified-Since", To_String (Last_Modified), Method => "POST");

      Client.Close (Connection);
   end Run;

   File : Stream_IO.File_Type;

begin
   Stream_IO.Create (File, Stream_IO.Out_File, "data.txt");
   String'Write (Stream_IO.Stream (File), "file content");
   Stream_IO.Close (File);

   Config.Set.Server_Name (CNF, "Conditional requests");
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
end Conditional_Requests;
