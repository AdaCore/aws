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
--  Check the handling of the Range requests (RFC 9110 14) with HTTP/1.1 and
--  HTTP/2, for a file and an in-memory answer:
--
--  - satisfiable ranges are answered with a 206 status, a Content-Range
--    header and only the requested data, a suffix range longer than the
--    content and a last position after the end are limited to the content;
--  - multiple ranges are answered with a multipart/byteranges body;
--  - unsatisfiable ranges are answered with a 416 status;
--  - the Range header is ignored if invalid, with an unknown unit, for a
--    request method other than GET or if the answer status is not 200;
--  - the Range header is ignored if the If-Range condition is false.

with Ada.Exceptions;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.Messages;
with AWS.MIME;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;

procedure Range_Requests is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   Content : constant String := "0123456789abcdefghij";

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Run (Protocol : HTTP_Protocol);
   --  Run the requests with the given protocol

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI : constant String := AWS.Status.URI (Request);
   begin
      if URI = "/file" then
         return Response.File (MIME.Text_Plain, "data.txt");

      elsif URI = "/etag" then
         return R : Response.Data :=
           Response.File (MIME.Text_Plain, "data.txt")
         do
            Response.Set.Add_Header (R, Messages.ETag_Token, """v1""");
         end return;

      elsif URI = "/notfound" then
         return Response.Build
           (MIME.Text_Plain, "not found page", Messages.S404);

      else
         return Response.Build (MIME.Text_Plain, Content);
      end if;
   end CB;

   ---------
   -- Run --
   ---------

   procedure Run (Protocol : HTTP_Protocol) is

      Connection : Client.HTTP_Connection;

      procedure Request
        (Label    : String;
         URI      : String;
         Value    : String;
         Method   : String := "GET";
         If_Range : String := "");
      --  Send a request with the given Range header value and output the
      --  answer.

      -------------
      -- Request --
      -------------

      procedure Request
        (Label    : String;
         URI      : String;
         Value    : String;
         Method   : String := "GET";
         If_Range : String := "")
      is
         List   : Client.Header_List;
         Result : Response.Data;
         Body_E : Unbounded_String;
      begin
         List.Add (Messages.Range_Token, Value);

         if If_Range /= "" then
            List.Add (Messages.If_Range_Token, If_Range);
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

         for C of String'(Response.Message_Body (Result)) loop
            case C is
               when ASCII.CR => Append (Body_E, "\r");
               when ASCII.LF => Append (Body_E, "\n");
               when others   => Append (Body_E, C);
            end case;
         end loop;

         Put ("   " & Label & ": "
              & Messages.Image (Response.Status_Code (Result)));

         if Response.Has_Header (Result, Messages.Content_Range_Token) then
            Put (" [" & Response.Header
                          (Result, Messages.Content_Range_Token) & "]");
         end if;

         if Response.Content_Type (Result) /= MIME.Text_Plain then
            Put (" [" & Response.Content_Type (Result) & "]");
         end if;

         Put_Line (" """ & To_String (Body_E) & '"');
      end Request;

      Last_Modified : Unbounded_String;

      URIs : constant array (1 .. 2) of Unbounded_String :=
               [To_Unbounded_String ("/file"),
                To_Unbounded_String ("/message")];

   begin
      Put_Line (if Protocol = HTTPv1 then "HTTP/1.1" else "HTTP/2");

      Client.Create
        (Connection,
         AWS.Server.Status.Local_URL (HTTP),
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => Protocol);

      for URI of URIs loop
         declare
            U : constant String := To_String (URI);
         begin
            Put_Line ("  " & U);
            Request ("first bytes", U, "bytes=0-4");
            Request ("from a position", U, "bytes=10-");
            Request ("suffix", U, "bytes=-5");
            Request ("suffix longer than the content", U, "bytes=-50");
            Request ("last position after the end", U, "bytes=15-100");
            Request ("two ranges", U, "bytes=0-1, 5-6");
            Request
              ("unsatisfiable range with a satisfiable one", U,
               "bytes=30-40,2-3");
            Request ("unsatisfiable", U, "bytes=30-40");
            Request ("invalid range", U, "bytes=5-2");
            Request ("unknown unit", U, "items=0-4");
            Request ("HEAD request", U, "bytes=0-4", Method => "HEAD");
            Request ("POST request", U, "bytes=0-4", Method => "POST");
         end;
      end loop;

      Put_Line ("  /notfound");
      Request ("error page", "/notfound", "bytes=0-4");

      Put_Line ("  /etag");
      Request
        ("If-Range same ETag", "/etag", "bytes=0-4", If_Range => """v1""");
      Request
        ("If-Range other ETag", "/etag", "bytes=0-4", If_Range => """v2""");
      Request
        ("If-Range weak ETag", "/etag", "bytes=0-4", If_Range => "W/""v1""");

      declare
         Result : Response.Data;
      begin
         Client.Get (Connection, Result, "/file");
         Last_Modified := To_Unbounded_String
           (Response.Header (Result, Messages.Last_Modified_Token));
      end;

      Request
        ("If-Range same date", "/file", "bytes=0-4",
         If_Range => To_String (Last_Modified));
      Request
        ("If-Range other date", "/file", "bytes=0-4",
         If_Range => "Sat, 01 Jan 2000 00:00:00 GMT");

      Client.Close (Connection);
   end Run;

   File : Stream_IO.File_Type;

begin
   Stream_IO.Create (File, Stream_IO.Out_File, "data.txt");
   String'Write (Stream_IO.Stream (File), Content);
   Stream_IO.Close (File);

   Config.Set.Server_Name (CNF, "Range requests");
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
end Range_Requests;
