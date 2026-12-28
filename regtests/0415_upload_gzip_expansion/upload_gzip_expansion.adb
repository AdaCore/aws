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

--  Check that the decoding of a request body using Content-Encoding gzip is
--  stopped as soon as the decoded size is above the upload size limit. The
--  body is a small compressed block (a single HTTP/1 read or HTTP/2 DATA
--  frame) with a very high expansion ratio. The decoded size reported in the
--  413 response must not be above the limit by more than the size of a
--  decoding buffer, the whole block must not be decoded.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

with ZLib;

procedure Upload_Gzip_Expansion is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   Limit       : constant := 10_000;
   Buffer_Size : constant := 4_096;
   --  Size of the buffer used to decode the body

   Data : constant Stream_Element_Array (1 .. 2_000_000) := [others => 0];

   HTTP : Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
   begin
      Put_Line
        ("   callback decoded size="
         & Utils.Image (Natural (Status.Binary_Size (Request))));
      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   ----------
   -- Post --
   ----------

   procedure Post (Label : String; Version : HTTP_Protocol) is
      Compressed : Utils.Stream_Element_Array_Access :=
                     Translator.Compress (Data, Header => ZLib.GZip);
      Connection : Client.HTTP_Connection;
      Headers    : Client.Header_List;
      R          : Response.Data;
   begin
      Put_Line (Label);
      Put_Line
        ("   compressed size below limit and below 4k: "
         & Boolean'Image (Compressed'Length < Buffer_Size));

      Headers.Add (Messages.Content_Encoding_Token, "gzip");

      Client.Create
        (Connection, Server.Status.Local_URL (HTTP),
         Timeouts     => Client.Timeouts (Each => 10.0),
         HTTP_Version => Version);

      Client.Post
        (Connection, R, Compressed.all,
         Content_Type => MIME.Application_Octet_Stream,
         Headers      => Headers);

      Put_Line ("   status=" & Messages.Image (Response.Status_Code (R)));

      --  The message ends with the decoded size when the body was rejected

      declare
         Message : constant String := Response.Message_Body (R);
         Colon   : constant Natural :=
                     Strings.Fixed.Index
                       (Message, ":", Going => Strings.Backward);
         Size    : Natural;
      begin
         if Colon = 0 then
            Put_Line ("   message: " & Message);
         else
            Size := Natural'Value (Message (Colon + 1 .. Message'Last));
            Put_Line
              ("   decoded size above limit: "
               & Boolean'Image (Size > Limit));
            Put_Line
              ("   decoding stopped near the limit: "
               & Boolean'Image (Size <= Limit + Buffer_Size));
         end if;
      end;

      Client.Close (Connection);
      Utils.Unchecked_Free (Compressed);
   end Post;

begin
   Config.Set.Server_Name (CNF, "Upload gzip expansion");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, Limit);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Post ("HTTP/1", HTTPv1);
   Post ("HTTP/2", HTTPv2);

   Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      Server.Shutdown (HTTP);
end Upload_Gzip_Expansion;
