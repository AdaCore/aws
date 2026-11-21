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

--  Check that the upload size limit is enforced on the decoded size of a
--  request body using Content-Encoding gzip. The compressed body is below
--  the limit but its decoded size is far above it. Checked with HTTP/1 and
--  HTTP/2, a small compressed body is still accepted.

with Ada.Exceptions;
with Ada.Streams;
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

procedure Upload_Limit_Gzip is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   Limit : constant := 1_024;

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

   procedure Post
     (Label : String; Version : HTTP_Protocol; Size : Positive)
   is
      Data       : constant Stream_Element_Array
                     (1 .. Stream_Element_Offset (Size)) :=
                       [others => Character'Pos ('a')];
      Compressed : Utils.Stream_Element_Array_Access :=
                     Translator.Compress (Data, Header => ZLib.GZip);
      Connection : Client.HTTP_Connection;
      Headers    : Client.Header_List;
      R          : Response.Data;
   begin
      Put_Line
        (Label & ", compressed size below limit: "
         & Boolean'Image (Compressed'Length < Limit));

      Headers.Add (Messages.Content_Encoding_Token, "gzip");

      Client.Create
        (Connection, Server.Status.Local_URL (HTTP),
         Timeouts     => Client.Timeouts (Each => 10.0),
         HTTP_Version => Version);

      Client.Post
        (Connection, R, Compressed.all,
         Content_Type => MIME.Text_Plain,
         Headers      => Headers);

      Put_Line ("   status=" & Messages.Image (Response.Status_Code (R)));

      Client.Close (Connection);
      Utils.Unchecked_Free (Compressed);
   end Post;

begin
   Config.Set.Server_Name (CNF, "Upload limit gzip");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, Limit);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Post ("HTTP/1, decoded size below limit", HTTPv1, 500);
   Post ("HTTP/1, decoded size above limit", HTTPv1, 200_000);
   Post ("HTTP/2, decoded size below limit", HTTPv2, 500);
   Post ("HTTP/2, decoded size above limit", HTTPv2, 200_000);

   Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      Server.Shutdown (HTTP);
end Upload_Limit_Gzip;
