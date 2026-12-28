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

--  Check that the upload size limit is enforced on all the decoded data of
--  a request body using Content-Encoding gzip, including the data only
--  produced when completing the decoding. This happens with a truncated
--  compressed body: some decoded data are only produced once the decoder is
--  told that there is no more input.
--
--  A body for which the completion of the decoding produces data is first
--  searched (decoding it in blocks of 4k as done by the server), then sent
--  with the upload size limit set to the decoded size before the
--  completion. The server must answer with a 413.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Resources.Streams.Memory.ZLib;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

with ZLib;

procedure Upload_Gzip_Flush is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use type Utils.Stream_Element_Array_Access;

   package Memory renames AWS.Resources.Streams.Memory;

   Block_Size : constant := 4_096;
   --  Size of the blocks read by the server

   HTTP : Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Body_Data : Utils.Stream_Element_Array_Access;
   Limit     : Stream_Element_Offset := 0;

   procedure Search;
   --  Set Body_Data and Limit with a truncated compressed body for which the
   --  completion of the decoding produces some data.

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
   begin
      Put_Line
        ("   callback decoded size above limit: "
         & Boolean'Image (Status.Binary_Size (Request) > Limit));
      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   ------------
   -- Search --
   ------------

   procedure Search is
      X : Long_Long_Integer := 7;
   begin
      for N in 1 .. 300 loop
         declare
            Data : Stream_Element_Array
                     (1 .. Stream_Element_Offset (N) * 997);
         begin
            for K in Data'Range loop
               X := (X * 1_103_515_245 + 12_345) mod 2 ** 31;
               Data (K) := (case N mod 3 is
                              when 0      => 0,
                              when 1      =>
                                Stream_Element ((X / 65_536) mod 256),
                              when others =>
                                Stream_Element ((X / 65_536) mod 4));
            end loop;

            for Cut in Stream_Element_Offset range 8 .. 12 loop
               declare
                  Compressed : Utils.Stream_Element_Array_Access :=
                                 Translator.Compress
                                   (Data, Header => ZLib.GZip);
                  Last       : constant Stream_Element_Offset :=
                                 Compressed'Last - Cut;
                  S          : Memory.ZLib.Stream_Type;
                  First      : Stream_Element_Offset := Compressed'First;
                  Before     : Stream_Element_Offset;
               begin
                  S.Inflate_Initialize (Header => ZLib.GZip);

                  while First <= Last loop
                     S.Append
                       (Compressed
                          (First
                           .. Stream_Element_Offset'Min
                                (First + Block_Size - 1, Last)));
                     First := First + Block_Size;
                  end loop;

                  Before := Memory.Stream_Type (S).Size;

                  begin
                     if S.Size > Before
                       and then Last - Compressed'First + 1 <= Before
                     then
                        Body_Data := new Stream_Element_Array'
                          (Compressed (Compressed'First .. Last));
                        Limit := Before;
                     end if;
                  exception
                     when others =>
                        --  The decoding cannot be completed, try another
                        null;
                  end;

                  S.Close;
                  Utils.Unchecked_Free (Compressed);

                  if Body_Data /= null then
                     return;
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Search;

   ----------
   -- Post --
   ----------

   procedure Post is
      Connection : Client.HTTP_Connection;
      Headers    : Client.Header_List;
      R          : Response.Data;
   begin
      Headers.Add (Messages.Content_Encoding_Token, "gzip");

      Client.Create
        (Connection, Server.Status.Local_URL (HTTP),
         Timeouts     => Client.Timeouts (Each => 10.0),
         HTTP_Version => HTTPv1);

      Client.Post
        (Connection, R, Body_Data.all,
         Content_Type => MIME.Application_Octet_Stream,
         Headers      => Headers);

      Put_Line ("   status=" & Messages.Image (Response.Status_Code (R)));

      Client.Close (Connection);
   end Post;

begin
   Search;

   Put_Line ("truncated gzip body found: " & Boolean'Image (Limit > 0));

   if Limit = 0 then
      return;
   end if;

   Config.Set.Server_Name (CNF, "Upload gzip flush");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, Positive (Limit));

   Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Put_Line ("HTTP/1, decoded size above limit only after completion");
   Post;

   Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      Server.Shutdown (HTTP);
end Upload_Gzip_Flush;
