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

--  Check that the HTTP/2 server handles a stream flow-control window made
--  negative by a change of SETTINGS_INITIAL_WINDOW_SIZE (RFC 7540 6.9.2).
--  The client advertises a window of 100 bytes for a response of 300 bytes,
--  then lowers the initial window size to 50: the stream window becomes -50.
--  The server must keep the connection, must not send DATA frames while
--  the window is not positive and must send the rest of the body once a
--  WINDOW_UPDATE frame makes the window positive again.

with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Ping;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;

procedure H2_Negative_Window is

   use Ada;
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
      URI : constant String := AWS.Status.URI (Request);
   begin
      Put_Line ("   callback " & URI);

      if URI = "/empty" then
         return Response.Build (MIME.Text_Plain, "");
      else
         return Response.Build
           (MIME.Text_Plain, Strings.Fixed."*" (300, 'x'));
      end if;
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

            elsif Frame.Kind = K_Ping and then Kind = K_Ping then
               Append (Frames, "K_PING");

               if Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                  Append (Frames, "+ACK");
               end if;

               Append (Frames, " ");
               Done := True;

            elsif Frame.Stream_Id = SID
              and then Frame.Kind in K_Headers | K_Continuation | K_Data
            then
               Append (Frames, Frame.Kind'Image);

               if Frame.Kind = K_Data then
                  Append
                    (Frames,
                     "("
                     & HTTP2.Frame.Data.Object (Frame).Payload_Length'Image
                     & ")");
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

   ---------------
   -- Read_Rest --
   ---------------

   procedure Read_Rest (SID : HTTP2.Stream_Id; Label : String) is
      Received : Natural := 0;
      Done     : Boolean := False;
   begin
      --  Read the DATA frames of stream SID until the end of the stream, the
      --  number of bytes is output as the frames depend on the scheduling.

      while not Done loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            if Frame.Kind = K_GoAway then
               Put_Line
                 ("   " & Label & ": GOAWAY "
                  & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
               return;

            elsif Frame.Kind = K_Data and then Frame.Stream_Id = SID then
               Received :=
                 Received + HTTP2.Frame.Data.Object (Frame).Payload_Length;
               Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
            end if;
         end;
      end loop;

      Put_Line
        ("   " & Label & ": DATA bytes received" & Received'Image
         & " and END_STREAM");

   exception
      when E : others =>
         Put_Line ("   " & Label & ": " & Exceptions.Exception_Name (E));
   end Read_Rest;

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

begin
   Config.Set.Server_Name (CNF, "H2 negative window");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   --  Open a prior knowledge HTTP/2 connection with an initial stream window
   --  size of 0.

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (5.0);

   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 100)])
     .Send (Sock.all);

   Put_Line ("response of 300 bytes with a stream window of 100");
   Send (1, "/data");
   Read_Until (1, K_Data, "frames received");

   --  Lower the initial window size, the stream window becomes -50. The PING
   --  checks that the connection is still alive and that no DATA frame has
   --  been sent.

   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 50)])
     .Send (Sock.all);
   HTTP2.Frame.Ping.Create.Send (Sock.all);
   Read_Until (1, K_Ping, "frames received after initial window size of 50");

   --  The stream window becomes 950, the rest of the body is sent

   HTTP2.Frame.Window_Update.Create (1, 1_000).Send (Sock.all);
   Read_Rest (1, "after window update of 1000");

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Negative_Window;
