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

--  Check that a response blocked by its stream flow-control window does not
--  prevent the responses of the other streams from being sent: the streams
--  on the same connection must not interfere with each other (RFC 7540
--  5.2). The client advertises an initial window size of 0. The response on
--  stream 1 is then blocked, only its HEADERS frame is sent. The response
--  on stream 3 must be sent once the window of stream 3 is opened, and the
--  response on stream 1 once its window is opened too.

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
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;

procedure H2_Blocked_Stream is

   use Ada;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Frame.Flags_Type;
   use type HTTP2.Stream_Id;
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

      return Response.Build
        (MIME.Text_Plain,
         (if URI = "/big" then Strings.Fixed."*" (1_000, 'x') else "ok"));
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
      --  Read frames until a frame of the given kind is received for stream
      --  SID or this stream is ended. The HEADERS and DATA frames received
      --  are output.

      while not Done loop
         declare
            Frame      : constant HTTP2.Frame.Object'Class :=
                           HTTP2.Frame.Read (Sock.all, Settings);
            End_Stream : constant Boolean :=
                           Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
         begin
            if Frame.Kind = K_Settings
              and then not Frame.Has_Flag (HTTP2.Frame.Ack_Flag)
            then
               HTTP2.Frame.Settings.Ack.Send (Sock.all);

            elsif Frame.Kind in K_Headers | K_Data then
               Append
                 (Frames,
                  Frame.Kind'Image & Frame.Stream_Id'Image
                  & (if Frame.Kind = K_Data
                     then "("
                          & HTTP2.Frame.Data.Object
                              (Frame).Payload_Length'Image
                          & ")"
                     else "")
                  & (if End_Stream then "+END_STREAM " else " "));

               Done := Frame.Stream_Id = SID
                 and then (End_Stream or else Frame.Kind = Kind);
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

begin
   Config.Set.Server_Name (CNF, "H2 blocked stream");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (5.0);

   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 0)])
     .Send (Sock.all);

   Put_Line ("request on stream 1 with no window");
   Send (1, "/big");
   Read_Until (1, K_Headers, "frames received");

   Put_Line ("request on stream 3, window of stream 3 opened");
   Send (3, "/small");
   HTTP2.Frame.Window_Update.Create (3, 100).Send (Sock.all);
   Read_Until (3, K_Data, "frames received");

   Put_Line ("window of stream 1 opened");
   HTTP2.Frame.Window_Update.Create (1, 1_000).Send (Sock.all);
   Read_Until (1, K_Data, "frames received");

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Blocked_Stream;
