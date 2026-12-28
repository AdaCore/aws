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

--  Check that frames sent by the client before it processes a RST_STREAM
--  from the server are minimally processed and discarded (RFC 7540 5.1).
--
--  The request content-length is above the upload size limit, the callback
--  rejects the upload so the server answers and resets the stream. The client
--  sends the whole body and trailing headers, either at once or after having
--  received the RST_STREAM. The trailing headers add an entry into the
--  header compression dynamic table which is used by the next request on the
--  same connection: the server must decode them to keep the header
--  compression state, must not take them into account for the upload, and
--  must not close the connection.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Headers;
with AWS.Messages;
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
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Reset_Trailers is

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

   --  Client side HTTP/2 connection state

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;
   Dec_Table : aliased HTTP2.HPACK.Table.Object;

   --  Current request state

   Current     : HTTP2.Stream_Id := 0;
   Done        : Boolean := False;
   Pong        : Boolean := False;
   Closed      : Boolean := False;
   Status_Code : Unbounded_String;
   Content     : Unbounded_String;
   Reset       : Unbounded_String;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      Is_Up : constant Boolean := AWS.Status.Is_Body_Uploaded (Request);
   begin
      Put_Line
        ("   callback " & AWS.Status.URI (Request)
         & " uploaded=" & Is_Up'Image
         & " x-trailer="
         & AWS.Status.Header (Request).Get ("x-trailer"));

      if not Is_Up then
         return Response.Build
           (MIME.Text_Plain, "rejected by callback",
            Status_Code => Messages.S413);
      else
         return Response.Build (MIME.Text_Plain, "ok");
      end if;
   end CB;

   --------------------
   -- Decode_Headers --
   --------------------

   function Decode_Headers
     (Frame : HTTP2.Frame.Headers.Object) return AWS.Headers.List
   is
      Length : constant Stream_Element_Count := Frame.Content_Length;
      I      : Stream_Element_Offset := 1;

      function End_Of_Stream return Boolean is (I > Length);

      function Next return Stream_Element;

      ----------
      -- Next --
      ----------

      function Next return Stream_Element is
         E : constant Stream_Element := Frame.Get (I);
      begin
         I := I + 1;
         return E;
      end Next;

      function Decode is new HTTP2.HPACK.Decode (End_Of_Stream, Next);

   begin
      return Decode (Dec_Table'Access, Settings'Access);
   end Decode_Headers;

   -------------------
   -- Process_Frame --
   -------------------

   procedure Process_Frame is
      Frame      : constant HTTP2.Frame.Object'Class :=
                     HTTP2.Frame.Read (Sock.all, Settings);
      End_Stream : constant Boolean :=
                     Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
   begin
      case Frame.Kind is
         when K_Settings =>
            if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
               Settings.Set (HTTP2.Frame.Settings.Object (Frame).Values);
               HTTP2.Frame.Settings.Ack.Send (Sock.all);
            end if;

         when K_Ping =>
            if Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
               Pong := True;
            end if;

         when K_Headers =>
            --  Always decoded to keep the header compression state

            declare
               List : constant AWS.Headers.List :=
                        Decode_Headers (HTTP2.Frame.Headers.Object (Frame));
            begin
               if Frame.Stream_Id = Current then
                  Status_Code := To_Unbounded_String (List.Get (":status"));
                  Done := Done or else End_Stream;
               end if;
            end;

         when K_Data =>
            if Frame.Stream_Id = Current then
               Append (Content, HTTP2.Frame.Data.Object (Frame).Payload);
               Done := Done or else End_Stream;
            end if;

         when K_RST_Stream =>
            if Frame.Stream_Id = Current then
               Reset := To_Unbounded_String
                 (HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
               Done := True;
            end if;

         when K_GoAway =>
            declare
               G : constant HTTP2.Frame.GoAway.Object :=
                     HTTP2.Frame.GoAway.Object (Frame);
            begin
               Put_Line ("   GOAWAY " & G.Error'Image
                         & (if G.Has_Data and then G.Has_Code_Message
                            then " " & G.Code'Image & " " & G.Message
                            else ""));
               Closed := True;
               Done   := True;
            end;

         when others =>
            null;
      end case;
   end Process_Frame;

   ----------------
   -- Get_Answer --
   ----------------

   procedure Get_Answer (Show_Reset : Boolean) is
   begin
      while not Done loop
         Process_Frame;
      end loop;

      if Closed then
         return;
      end if;

      --  Synchronize with the server to read any RST_STREAM for this stream,
      --  and to make sure the frames sent have been processed.

      HTTP2.Frame.Ping.Create.Send (Sock.all);

      while not Pong and then not Closed loop
         Process_Frame;
      end loop;

      if not Closed then
         Put_Line
           ("   status=" & To_String (Status_Code)
            & " body=""" & To_String (Content) & '"'
            & (if Show_Reset and then Reset /= Null_Unbounded_String
               then " RST_STREAM " & To_String (Reset)
               else ""));
      end if;
   end Get_Answer;

   -----------------
   -- New_Request --
   -----------------

   procedure New_Request (Label : String; SID : HTTP2.Stream_Id) is
   begin
      Put_Line (Label);

      Current     := SID;
      Done        := False;
      Pong        := False;
      Status_Code := Null_Unbounded_String;
      Content     := Null_Unbounded_String;
      Reset       := Null_Unbounded_String;
   end New_Request;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request (SID : HTTP2.Stream_Id) is
      List : AWS.Headers.List;
   begin
      List.Add (":method", "POST");
      List.Add (":scheme", "http");
      List.Add (":path", "/upload");
      List.Add (":authority", "localhost");
      List.Add ("content-type", MIME.Text_Plain);
      List.Add ("content-length", "5000");

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock.all);

      for K in 1 .. 5 loop
         HTTP2.Frame.Data.Create
           (SID,
            new Stream_Element_Array'(1 .. 1_000 => Character'Pos ('x')),
            End_Stream => False).Send (Sock.all);
      end loop;
   end Send_Request;

   -------------------
   -- Send_Trailers --
   -------------------

   procedure Send_Trailers (SID : HTTP2.Stream_Id; Value : String) is
      Trailers : AWS.Headers.List;
   begin
      --  The header is added into the dynamic table. A name not in the static
      --  table is used as the encoder looks up the static table first for a
      --  name, so only such a name is later encoded as a reference to the
      --  dynamic table entry.

      Trailers.Add ("x-trailer", Value);

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, Trailers,
         Flags => HTTP2.Frame.End_Headers_Flag
                  or HTTP2.Frame.End_Stream_Flag).Send (Sock.all);
   end Send_Trailers;

   ---------------
   -- Send_Next --
   ---------------

   procedure Send_Next (SID : HTTP2.Stream_Id; Value : String) is
      List : AWS.Headers.List;
   begin
      --  The "x-trailer" header is encoded as a reference to the dynamic
      --  table entry added by the trailing headers.

      New_Request ("next request using the header compression state", SID);

      List.Add (":method", "GET");
      List.Add (":scheme", "http");
      List.Add (":path", "/next");
      List.Add (":authority", "localhost");
      List.Add ("x-trailer", Value);

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag
                  or HTTP2.Frame.End_Stream_Flag).Send (Sock.all);

      Get_Answer (Show_Reset => True);
   end Send_Next;

begin
   Config.Set.Server_Name (CNF, "H2 reset trailers");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, 1_024);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   --  Open a prior knowledge HTTP/2 connection

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (10.0);

   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.To_Set (CNF)).Send (Sock.all);

   --  The request content-length is above the limit. The body and trailing
   --  headers are sent without waiting for the answer, so the trailers may
   --  be received by the server before or after it resets the stream. The
   --  RST_STREAM is not reported as it depends on this timing.

   New_Request ("trailers sent with the body", 1);
   Send_Request (1);
   Send_Trailers (1, "proxy-a");
   Get_Answer (Show_Reset => False);

   if not Closed then
      Send_Next (3, "proxy-a");
   end if;

   --  Same request but the trailers are sent after the answer and the
   --  RST_STREAM have been received, as if they were queued before the
   --  client processed the RST_STREAM.

   if not Closed then
      New_Request ("trailers sent after the reset", 5);
      Send_Request (5);

      while Reset = Null_Unbounded_String and then not Closed loop
         Process_Frame;
      end loop;

      Send_Trailers (5, "proxy-b");
      Get_Answer (Show_Reset => True);
   end if;

   if not Closed then
      Send_Next (7, "proxy-b");
   end if;

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Reset_Trailers;
