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
--  Check the handling of the HTTP/2 SETTINGS frames (RFC 7540 6.5):
--
--  - an empty SETTINGS frame, or with only unknown settings, is valid and
--    acknowledged;
--  - a SETTINGS frame with the ACK flag and a payload is a FRAME_SIZE_ERROR,
--    a SETTINGS frame on a stream is a PROTOCOL_ERROR, even with only
--    unknown settings;
--  - the settings are processed in the order they appear, the last value
--    of a setting is used;
--  - a change of the initial window size making a stream window exceed the
--    maximum is a FLOW_CONTROL_ERROR (RFC 7540 6.9.2).

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;

procedure H2_Settings_Frames is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock     : Net.Socket_Access;
   Settings : HTTP2.Connection.Object;

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Open;
   procedure Close;

   procedure Send_Frame
     (Kind  : Stream_Element;
      Flags : Stream_Element;
      Id    : HTTP2.Stream_Id;
      Data  : Stream_Element_Array := [1 .. 0 => 0]);
   --  Send a frame

   procedure Wait (Id : HTTP2.Stream_Id);
   --  Read the frames until the answer on stream Id is complete, the stream
   --  is reset or the connection terminated, output the result. The windows
   --  are restored for the DATA frames received.

   --  The header block of a GET request: :method GET, :scheme http, :path
   --  (literal without indexing, indexed name), :authority localhost

   function Request (Path : String) return Stream_Element_Array is
     (Stream_Element_Array'[16#82#, 16#86#, 16#04#,
                            Stream_Element (Path'Length)]
      & Stream_Element_Array'(for C of Path => Character'Pos (C))
      & Stream_Element_Array'[16#01#, 9]
      & Stream_Element_Array'
          (for C of String'("localhost") => Character'Pos (C)));

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI : constant String := AWS.Status.URI (Request);
   begin
      if URI = "/big" then
         return Response.Build
           (MIME.Text_Plain, String'(1 .. 100_000 => 'x'));

      elsif URI = "/close" then
         return R : Response.Data := Response.Build (MIME.Text_Plain, "bye")
         do
            Response.Set.Keep_Alive (R, False);
         end return;

      else
         return Response.Build (MIME.Text_Plain, "hello");
      end if;
   end CB;

   -----------
   -- Close --
   -----------

   procedure Close is
   begin
      Net.Shutdown (Sock.all);
      Net.Free (Sock);
   end Close;

   ----------
   -- Open --
   ----------

   procedure Open is
      New_Settings : HTTP2.Connection.Object;
   begin
      Settings := New_Settings;

      Sock := Net.Socket (False);
      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Sock.Set_Timeout (5.0);

      Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
      HTTP2.Frame.Settings.Create
        (HTTP2.Frame.Settings.Set'
           [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
        .Send (Sock.all);
   end Open;

   ----------------
   -- Send_Frame --
   ----------------

   procedure Send_Frame
     (Kind  : Stream_Element;
      Flags : Stream_Element;
      Id    : HTTP2.Stream_Id;
      Data  : Stream_Element_Array := [1 .. 0 => 0])
   is
      L : constant Natural := Data'Length;
      I : constant Natural := Natural (Id);
   begin
      Net.Buffered.Write
        (Sock.all,
         Stream_Element_Array'
           [0, Stream_Element (L / 256), Stream_Element (L mod 256),
            Kind, Flags,
            Stream_Element (I / 2 ** 24), Stream_Element (I / 2 ** 16 mod 256),
            Stream_Element (I / 256 mod 256), Stream_Element (I mod 256)]);
      Net.Buffered.Write (Sock.all, Data);
      Net.Buffered.Flush (Sock.all);
   end Send_Frame;

   ----------
   -- Wait --
   ----------

   procedure Wait (Id : HTTP2.Stream_Id) is
      Received : Natural := 0;
   begin
      loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            case Frame.Kind is
               when K_Settings =>
                  if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                     HTTP2.Frame.Settings.Ack.Send (Sock.all);

                  elsif Id = 0 then
                     Put_Line ("   SETTINGS acknowledged");
                     return;
                  end if;

               when K_GoAway =>
                  Put_Line
                    ("   GOAWAY "
                     & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                  return;

               when K_RST_Stream =>
                  if Frame.Stream_Id = Id then
                     Put_Line
                       ("   RST_STREAM "
                        & HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
                     return;
                  end if;

               when K_Headers =>
                  if Frame.Stream_Id = Id
                    and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
                  then
                     Put_Line ("   answered without body");
                     return;
                  end if;

               when K_Data =>
                  declare
                     L : constant Natural := Natural (Frame.Length);
                  begin
                     if L > 0
                       and then not Frame.Has_Flag
                                      (HTTP2.Frame.End_Stream_Flag)
                     then
                        Send_Frame
                          (8, 0, 0,
                           [0, 0, Stream_Element (L / 256),
                            Stream_Element (L mod 256)]);
                        Send_Frame
                          (8, 0, Frame.Stream_Id,
                           [0, 0, Stream_Element (L / 256),
                            Stream_Element (L mod 256)]);
                     end if;

                     if Frame.Stream_Id = Id then
                        if Received = 0 then
                           Put_Line ("   first DATA frame of" & L'Image);
                        end if;

                        Received := Received + L;

                        if Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
                           Put_Line
                             ("   answered with" & Received'Image
                              & " bytes");
                           return;
                        end if;
                     end if;
                  end;

               when others =>
                  null;
            end case;
         end;
      end loop;

   exception
      when Net.Socket_Error =>
         Put_Line ("   connection closed");
   end Wait;

   Authority : constant Stream_Element_Array :=
                 Stream_Element_Array'[16#01#, 9]
                 & Stream_Element_Array'
                     (for C of String'("localhost") => Character'Pos (C));
   --  :authority localhost

   Get_Block : constant Stream_Element_Array :=
                 Stream_Element_Array'[16#82#, 16#86#, 16#84#] & Authority;
   --  GET /

   Get_Block_Big : constant Stream_Element_Array :=
                     Stream_Element_Array'[16#82#, 16#86#, 16#04#, 4]
                     & Stream_Element_Array'
                         (for C of String'("/big") => Character'Pos (C))
                     & Authority;
   --  GET /big

   Post_Block : constant Stream_Element_Array :=
                  Stream_Element_Array'[16#83#, 16#86#, 16#84#] & Authority;
   --  POST /

begin
   Config.Set.Server_Name (CNF, "H2 settings frames");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Put_Line ("empty SETTINGS frame");
   Open;
   Wait (0);
   Send_Frame (4, 0, 0);
   Wait (0);
   Close;

   Put_Line ("SETTINGS frame with only unknown settings");
   Open;
   Wait (0);
   Send_Frame (4, 0, 0, [16#FF#, 16#00#, 0, 0, 0, 1]);
   Wait (0);
   Close;

   Put_Line ("SETTINGS acknowledgment with unknown settings");
   Open;
   Wait (0);
   Send_Frame (4, 1, 0, [16#FF#, 16#00#, 0, 0, 0, 1]);
   Wait (0);
   Close;

   Put_Line ("SETTINGS frame on a stream with unknown settings");
   Open;
   Wait (0);
   Send_Frame (4, 0, 1, [16#FF#, 16#00#, 0, 0, 0, 1]);
   Wait (0);
   Close;

   Put_Line ("initial window size set twice after an unknown setting");
   Open;
   Wait (0);
   Send_Frame
     (4, 0, 0,
      [16#FF#, 16#00#, 0, 0, 0, 1,
       0, 4, 0, 0, 0, 10,
       0, 4, 0, 0, 0, 20]);
   Wait (0);
   Send_Frame (1, 5, 1, Get_Block_Big);
   Wait (1);
   Close;

   Put_Line ("initial window size change above the maximum window");
   Open;
   Wait (0);

   --  A request without END_STREAM, its window is set to the maximum then
   --  the initial window size is increased.

   Send_Frame (1, 4, 1, Post_Block);
   Send_Frame (8, 0, 1, [16#7F#, 16#FF#, 0, 0]);
   Send_Frame (4, 0, 0, [0, 4, 0, 1, 0, 0]);
   Wait (1);
   Close;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Settings_Frames;
