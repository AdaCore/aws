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

--  Check that the HTTP/2 server answers a request received just after a
--  frame which needs an acknowledgment (PING or SETTINGS). Both frames are
--  sent in a single write, the acknowledgment is then waiting to be sent
--  when the request is handled. The response must still be sent without
--  waiting for another frame from the client, the acknowledgment is not
--  subject to flow control (RFC 7540 6.5.3, 6.7 and 6.9).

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

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Ack_Before_Request is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Frame.Flags_Type;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;

   Ping_Frame     : constant Stream_Element_Array :=
                      [0, 0, 8,         --  length
                       6,               --  type PING
                       0,               --  flags
                       0, 0, 0, 0,      --  stream 0
                       1, 2, 3, 4, 5, 6, 7, 8];
   Settings_Frame : constant Stream_Element_Array :=
                      [0, 0, 6,         --  length
                       4,               --  type SETTINGS
                       0,               --  flags
                       0, 0, 0, 0,      --  stream 0
                       0, 4,            --  SETTINGS_INITIAL_WINDOW_SIZE
                       0, 0, 255, 255]; --  65535
   --  Frames written without being flushed, they are sent with the HEADERS
   --  frame of the request.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      Put_Line ("   callback " & AWS.Status.URI (Request));
      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   -------------------
   -- Exchange_Init --
   -------------------

   procedure Exchange_Init is
      Got_Settings : Boolean := False;
      Got_Ack      : Boolean := False;
   begin
      --  Read the server SETTINGS frame, acknowledge it and wait for the
      --  acknowledgment of the client SETTINGS frame.

      while not (Got_Settings and then Got_Ack) loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            if Frame.Kind = K_Settings then
               if Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                  Got_Ack := True;
               else
                  HTTP2.Frame.Settings.Ack.Send (Sock.all);
                  Got_Settings := True;
               end if;
            end if;
         end;
      end loop;
   end Exchange_Init;

   -------------
   -- Request --
   -------------

   procedure Request
     (Label : String;
      Frame : Stream_Element_Array;
      SID   : HTTP2.Stream_Id;
      Path  : String)
   is
      List   : AWS.Headers.List;
      Frames : Unbounded_String;
      Done   : Boolean := False;
   begin
      Put_Line (Label);

      List.Add (":method", "GET");
      List.Add (":scheme", "http");
      List.Add (":path", Path);
      List.Add (":authority", "localhost");

      Net.Buffered.Write (Sock.all, Frame);

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag
                  or HTTP2.Frame.End_Stream_Flag).Send (Sock.all);

      --  Read frames until the end of the response

      while not Done loop
         declare
            use type HTTP2.Stream_Id;

            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            Append (Frames, Frame.Kind'Image);

            if Frame.Stream_Id = 0 then
               if Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                  Append (Frames, "+ACK");
               end if;

            elsif Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
               Append (Frames, "+END_STREAM");
               Done := Frame.Stream_Id = SID;
            end if;

            Append (Frames, " ");
         end;
      end loop;

      Put_Line ("   frames received: " & To_String (Frames));

   exception
      when E : others =>
         Put_Line
           ("   frames received: " & To_String (Frames)
            & Exceptions.Exception_Name (E));
   end Request;

begin
   Config.Set.Server_Name (CNF, "H2 ack before request");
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
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
     .Send (Sock.all);

   Exchange_Init;

   Request ("PING and request sent together", Ping_Frame, 1, "/ping");
   Request ("SETTINGS and request sent together", Settings_Frame, 3, "/set");

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Ack_Before_Request;
