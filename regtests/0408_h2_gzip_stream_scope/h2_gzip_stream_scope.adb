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

--  Check that when the decoded size of an HTTP/2 request body (Content-Encoding
--  gzip) is above the upload size limit, only this request is answered with
--  a 413 response. The connection is kept and a second request on the same
--  connection is answered.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

with ZLib;

procedure H2_Gzip_Stream_Scope is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use type HTTP2.Frame.Flags_Type;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      Put_Line
        ("   callback " & AWS.Status.URI (Request) & " decoded size="
         & Utils.Image (Natural (AWS.Status.Binary_Size (Request))));
      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   ----------------
   -- Read_Until --
   ----------------

   procedure Read_Until
     (SID : HTTP2.Stream_Id; Kind : HTTP2.Frame.Kind_Type; Label : String)
   is
      Frames : Unbounded_String;
      Done   : Boolean := False;
   begin
      --  Read frames for stream SID until a frame of the given kind is
      --  received or the stream is ended.

      while not Done loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
            End_Stream : constant Boolean :=
                           Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
         begin
            if Frame.Kind = K_Settings
              and then not Frame.Has_Flag (HTTP2.Frame.Ack_Flag)
            then
               HTTP2.Frame.Settings.Ack.Send (Sock.all);

            elsif Frame.Kind = K_GoAway then
               Append
                 (Frames,
                  "GOAWAY "
                  & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
               Done := True;

            elsif Frame.Stream_Id = SID
              and then Frame.Kind in K_Headers | K_Continuation | K_Data
            then
               Append (Frames, Frame.Kind'Image);

               if Frame.Kind = K_Data then
                  Append
                    (Frames,
                     "(""" & To_String
                       (HTTP2.Frame.Data.Object (Frame).Payload) & """)");
               end if;

               if End_Stream then
                  Append (Frames, "+END_STREAM");
               end if;

               Append (Frames, " ");

               Done := End_Stream or else Frame.Kind = Kind;
            end if;
         end;
      end loop;

      Put_Line ("   " & Label & ": " & To_String (Frames));

   exception
      when E : others =>
         Put_Line
           ("   " & Label & ": " & To_String (Frames)
            & Exceptions.Exception_Name (E));
   end Read_Until;

   ----------
   -- Send --
   ----------

   procedure Send (SID : HTTP2.Stream_Id; Path : String) is
      List : AWS.Headers.List;
   begin
      List.Add (":method", "GET");
      List.Add (":scheme", "http");
      List.Add (":path", Path);
      List.Add (":authority", "localhost");

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag
                  or HTTP2.Frame.End_Stream_Flag).Send (Sock.all);
   end Send;

   ---------------
   -- Send_Gzip --
   ---------------

   procedure Send_Gzip (SID : HTTP2.Stream_Id; Size : Positive) is
      Data       : constant Stream_Element_Array
                     (1 .. Stream_Element_Offset (Size)) :=
                       [others => Character'Pos ('a')];
      Compressed : constant Utils.Stream_Element_Array_Access :=
                     Translator.Compress (Data, Header => ZLib.GZip);
      List       : AWS.Headers.List;
   begin
      Put_Line
        ("   compressed size below limit: "
         & Boolean'Image (Compressed'Length < 1_024));

      List.Add (":method", "POST");
      List.Add (":scheme", "http");
      List.Add (":path", "/upload");
      List.Add (":authority", "localhost");
      List.Add ("content-type", MIME.Text_Plain);
      List.Add ("content-encoding", "gzip");
      List.Add ("content-length", Utils.Image (Natural (Compressed'Length)));

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock.all);

      --  The frame takes ownership of the compressed data

      HTTP2.Frame.Data.Create (SID, Compressed, End_Stream => True)
        .Send (Sock.all);
   end Send_Gzip;

begin
   Config.Set.Server_Name (CNF, "H2 gzip stream scope");
   Config.Set.Upload_Size_Limit (CNF, 1_024);
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   --  Open a prior knowledge HTTP/2 connection

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (5.0);

   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.To_Set (CNF)).Send (Sock.all);

   Put_Line ("gzip request, decoded size above limit");
   Send_Gzip (1, 200_000);
   Read_Until (1, K_Data, "frames received");

   Put_Line ("second request on the same connection");
   Send (3, "/next");
   Read_Until (3, K_Data, "frames received");

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Gzip_Stream_Scope;
