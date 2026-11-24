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

--  Check the acknowledgment of the SETTINGS frames by the HTTP/2 server
--  (RFC 7540 6.5.3):
--
--  - the first SETTINGS frame of the client is acknowledged, after the
--    SETTINGS frame of the server which must be its first frame (RFC 7540
--    3.5);
--
--  - a SETTINGS frame with the ACK flag set is not acknowledged (RFC 7540
--    6.5);
--
--  - a SETTINGS frame with only unknown settings is acknowledged, the
--    settings are ignored (RFC 7540 6.5.2).

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Ping;
with AWS.HTTP2.Frame.Settings;

procedure H2_Settings_Ack is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock     : Net.Socket_Access;
   Settings : aliased HTTP2.Connection.Object;

   Unknown_Settings : constant Stream_Element_Array :=
                        [0, 0, 6,         --  length
                         4,               --  type SETTINGS
                         0,               --  flags
                         0, 0, 0, 0,      --  stream 0
                         0, 16#FF#,       --  unknown setting
                         0, 0, 0, 1];     --  value

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "ok"));

   ----------------
   -- Read_Until --
   ----------------

   procedure Read_Until (Kind : HTTP2.Frame.Kind_Type; Label : String) is
      Frames : Unbounded_String;
      Done   : Boolean := False;
   begin
      --  Read frames until a frame of the given kind with the ACK flag set is
      --  received, all frames received are output.

      while not Done loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
            Ack   : constant Boolean :=
                      Frame.Has_Flag (HTTP2.Frame.Ack_Flag);
         begin
            Append (Frames, Frame.Kind'Image & (if Ack then "+ACK " else " "));
            Done := Frame.Kind = Kind and then Ack;
         end;
      end loop;

      Put_Line ("   " & Label & ": " & To_String (Frames));

   exception
      when E : others =>
         Put_Line
           ("   " & Label & ": " & To_String (Frames)
            & Exceptions.Exception_Name (E));
   end Read_Until;

begin
   Config.Set.Server_Name (CNF, "H2 settings ack");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (5.0);

   Put_Line ("client connection preface");
   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
     .Send (Sock.all);
   Read_Until (K_Settings, "frames received");

   --  The frames which must not be answered are followed by a delay so that
   --  an answer would be received before the PING ACK.

   Put_Line ("acknowledgment of the server settings");
   HTTP2.Frame.Settings.Ack.Send (Sock.all);
   delay 0.2;
   HTTP2.Frame.Ping.Create.Send (Sock.all);
   Read_Until (K_Ping, "frames received");

   Put_Line ("unexpected settings acknowledgment");
   HTTP2.Frame.Settings.Ack.Send (Sock.all);
   delay 0.2;
   HTTP2.Frame.Ping.Create.Send (Sock.all);
   Read_Until (K_Ping, "frames received");

   Put_Line ("settings with only an unknown setting");
   Net.Buffered.Write (Sock.all, Unknown_Settings);
   Net.Buffered.Flush (Sock.all);
   Read_Until (K_Settings, "frames received");

   Put_Line ("settings");
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 32_768)])
     .Send (Sock.all);
   Read_Until (K_Settings, "frames received");

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Settings_Ack;
