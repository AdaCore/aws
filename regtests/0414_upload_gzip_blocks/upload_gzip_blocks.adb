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

--  Check that a request body using Content-Encoding gzip is properly decoded
--  when it is received in several blocks (HTTP/1 reads) or DATA frames
--  (HTTP/2). The upload size limit is checked on the decoded size after
--  each block, this must not terminate the decoding before the end of the
--  body. A body whose decoded size is above the limit is still rejected.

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

procedure Upload_Gzip_Blocks is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   Limit : constant := 50_000;

   function Generate
     (Size : Stream_Element_Offset) return Stream_Element_Array;
   --  Returns Size bytes of pseudo-random data, the compressed size is then
   --  close to Size.

   --------------
   -- Generate --
   --------------

   function Generate
     (Size : Stream_Element_Offset) return Stream_Element_Array
   is
      R : Stream_Element_Array (1 .. Size);
      X : Long_Long_Integer := 12_345;
   begin
      for K in R'Range loop
         X := (X * 1_103_515_245 + 12_345) mod 2 ** 31;
         R (K) := Stream_Element ((X / 65_536) mod 256);
      end loop;

      return R;
   end Generate;

   Small : constant Stream_Element_Array := Generate (40_000);
   Large : constant Stream_Element_Array := Small & [1 .. 160_000 => 0];
   --  The compressed size of both is above the size of an HTTP/2 DATA frame
   --  and below the limit, only the decoded size of Large is above the limit.

   HTTP : Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      Data : constant Stream_Element_Array := Status.Binary_Data (Request);
   begin
      Put_Line
        ("   callback decoded size=" & Utils.Image (Natural (Data'Length))
         & " data ok=" & Boolean'Image (Data = Small));
      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   ----------
   -- Post --
   ----------

   procedure Post
     (Label   : String;
      Version : HTTP_Protocol;
      Data    : Stream_Element_Array)
   is
      Compressed : Utils.Stream_Element_Array_Access :=
                     Translator.Compress (Data, Header => ZLib.GZip);
      Connection : Client.HTTP_Connection;
      Headers    : Client.Header_List;
      R          : Response.Data;
   begin
      Put_Line (Label);
      Put_Line
        ("   compressed size below limit and above 16k: "
         & Boolean'Image
             (Compressed'Length < Limit and then Compressed'Length > 16_384));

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

      Client.Close (Connection);
      Utils.Unchecked_Free (Compressed);
   end Post;

begin
   Config.Set.Server_Name (CNF, "Upload gzip blocks");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, Limit);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Post ("HTTP/1, decoded size below limit", HTTPv1, Small);
   Post ("HTTP/1, decoded size above limit", HTTPv1, Large);
   Post ("HTTP/2, decoded size below limit", HTTPv2, Small);
   Post ("HTTP/2, decoded size above limit", HTTPv2, Large);

   Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      Server.Shutdown (HTTP);
end Upload_Gzip_Blocks;
