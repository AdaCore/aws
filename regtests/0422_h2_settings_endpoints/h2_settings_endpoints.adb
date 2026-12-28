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
--  Check that the settings of the HTTP/2 server and of the client are not
--  mixed. The server settings constrain what the server receives and the
--  client settings what the server sends (RFC 7540 6.5.1 and 6.5.2).
--
--  The server is configured with a maximum frame size and an initial window
--  size above the default values, the client does not send these settings
--  or sends the default values:
--
--  - the DATA frames sent by the server must not be larger than the default
--    maximum frame size and must respect the client stream windows;
--  - the server must accept DATA frames up to its own maximum frame size;
--  - a client not accepting server initiated streams must be able to send
--    requests;
--  - the window updates sent by the server must be based on its own initial
--    window size;
--  - the header compression table used by the server must not be larger
--    than the default size when the client allows a larger size, and a
--    lower size set by the client must be signaled (RFC 7541 4.2).

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Parameters;
with AWS.Response.Set;
with AWS.Server.Context;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;
with AWS.HTTP2.Stream;

procedure H2_Settings_Endpoints is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Byte_4;
   use type HTTP2.Frame.Flags_Type;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   package FS renames HTTP2.Frame.Settings;
   package WU renames HTTP2.Frame.Window_Update;

   Server_Window     : constant := 1_000_000;
   Server_Frame_Size : constant := 65_536;
   Default_Window    : constant := 65_535;
   Max_Window        : constant := 2 ** 31 - 1;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI : constant String := AWS.Status.URI (Request);
      P   : constant Parameters.List := AWS.Status.Parameters (Request);
   begin
      if URI = "/data" then
         return Response.Build
           (MIME.Text_Plain,
            String'(1 .. Positive'Value (P.Get ("size")) => 'x'));

      elsif URI = "/upload" then
         return Response.Build
           (MIME.Text_Plain,
            "received "
            & Utils.Image (Natural (AWS.Status.Binary_Size (Request)))
            & " bytes");

      elsif URI = "/hdr" then
         return R : Response.Data :=
           Response.Build (MIME.Text_Plain, "ok")
         do
            Response.Set.Add_Header (R, "x-const", "constant-value");
            Response.Set.Add_Header
              (R, "x-big",
               String'(1 .. 1_000 =>
                         Character'Val
                           (Character'Pos ('a')
                            + Natural'Value (P.Get ("n")))));
         end return;

      else
         return Response.Build (MIME.Text_Plain, "hello");
      end if;
   end CB;

   --------------------
   -- Client context --
   --------------------

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;
   Dec_Table : aliased HTTP2.HPACK.Table.Object;
   Ctx       : constant AWS.Server.Context.Object :=
                 (null, 1, Enc_Table'Access, Dec_Table'Access,
                  Settings'Access);

   Send_Stream_Window : Integer;
   Send_Conn_Window   : Integer;
   Window_Overflow    : Boolean;
   --  The client windows for the data sent to the server

   type Answer is record
      Headers       : AWS.Headers.List;
      Content       : Unbounded_String;
      Largest_Frame : Natural := 0;
      Window_Error  : Boolean := False;
      Error         : Unbounded_String;
      Done          : Boolean := False;
   end record;

   procedure Open (Values : FS.Set);
   --  Open a connection to the server, the client sends the given settings

   procedure Close;
   --  Close the connection

   procedure Process_Frame (SID : HTTP2.Stream_Id; A : in out Answer);
   --  Read and process a frame received from the server

   procedure Send_Request
     (SID       : HTTP2.Stream_Id;
      Method    : String;
      Path      : String;
      Body_Size : Natural := 0);
   --  Send a request header block

   function Get_Answer (SID : HTTP2.Stream_Id) return Answer;
   --  Read frames until the answer on SID is complete or an error is
   --  received.

   procedure Put_Answer (A : Answer; With_Content : Boolean := True);
   --  Output the status and content of the answer

   Stream            : HTTP2.Stream.Object;
   Stream_Recv       : Integer := Default_Window;
   --  The client stream window for the data received, updated only when
   --  exhausted to check that the server respects it.

   -----------
   -- Close --
   -----------

   procedure Close is
   begin
      Net.Shutdown (Sock.all);
      Net.Free (Sock);
   end Close;

   ----------------
   -- Get_Answer --
   ----------------

   function Get_Answer (SID : HTTP2.Stream_Id) return Answer is
   begin
      return A : Answer do
         Stream := HTTP2.Stream.Create (Sock, SID, Default_Window);
         Stream_Recv := Default_Window;

         while not A.Done loop
            Process_Frame (SID, A);
         end loop;

         A.Headers := Stream.Headers;
      end return;

   exception
      when E : others =>
         return A : Answer do
            A.Error := To_Unbounded_String
              ("exception " & Exceptions.Exception_Message (E));
         end return;
   end Get_Answer;

   ----------
   -- Open --
   ----------

   procedure Open (Values : FS.Set) is
      New_Settings : HTTP2.Connection.Object;
   begin
      Settings := New_Settings;

      --  The client accepts any frame size, the server is responsible for
      --  sending frames not above the client maximum frame size.

      Settings.Set
        (FS.Set'[1 => (FS.MAX_FRAME_SIZE, 2 ** 24 - 1)],
         From => HTTP2.Connection.Local);

      Enc_Table.Clear;
      Dec_Table.Clear;

      Send_Stream_Window := Default_Window;
      Send_Conn_Window := Default_Window;
      Window_Overflow := False;

      Sock := Net.Socket (False);
      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Sock.Set_Timeout (5.0);

      Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);

      if Values'Length = 0 then
         --  An empty SETTINGS frame, all the default values are used

         Net.Buffered.Write
           (Sock.all, Stream_Element_Array'[0, 0, 0, 4, 0, 0, 0, 0, 0]);
         Net.Buffered.Flush (Sock.all);
      else
         FS.Create (Values).Send (Sock.all);
      end if;
   end Open;

   -------------------
   -- Process_Frame --
   -------------------

   procedure Process_Frame (SID : HTTP2.Stream_Id; A : in out Answer) is
      Frame : constant HTTP2.Frame.Object'Class :=
                HTTP2.Frame.Read (Sock.all, Settings);
      Error : HTTP2.Error_Codes;
   begin
      case Frame.Kind is
         when K_Settings =>
            if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
               declare
                  Previous : constant Integer :=
                               Settings.Initial_Window_Size
                                 (HTTP2.Connection.Peer);
               begin
                  Settings.Set (FS.Object (Frame).Values);
                  Send_Stream_Window := Send_Stream_Window
                    + Settings.Initial_Window_Size (HTTP2.Connection.Peer)
                    - Previous;
               end;

               FS.Ack.Send (Sock.all);
            end if;

         when K_Window_Update =>
            declare
               Increment : constant Integer :=
                             Integer (WU.Object (Frame).Size_Increment);
            begin
               if Frame.Stream_Id = 0 then
                  if Send_Conn_Window > Max_Window - Increment then
                     Window_Overflow := True;
                  else
                     Send_Conn_Window := Send_Conn_Window + Increment;
                  end if;

               elsif Frame.Stream_Id = SID then
                  if Send_Stream_Window > Max_Window - Increment then
                     Window_Overflow := True;
                  else
                     Send_Stream_Window := Send_Stream_Window + Increment;
                  end if;
               end if;
            end;

         when K_Headers | K_Continuation =>
            if Frame.Stream_Id = SID then
               Stream.Received_Frame (Ctx, Frame, Error);

               if Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
                 and then Frame.Kind = K_Headers
               then
                  A.Done := True;
               end if;
            end if;

         when K_Data =>
            declare
               Length : constant Natural := Natural (Frame.Length);
            begin
               A.Largest_Frame := Natural'Max (A.Largest_Frame, Length);
               Append (A.Content, HTTP2.Frame.Data.Object (Frame).Payload);
               A.Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

               if Length > 0 then
                  --  The connection window is always restored, the stream
                  --  window only once exhausted.

                  WU.Create (0, WU.Size_Increment_Type (Length))
                    .Send (Sock.all);

                  Stream_Recv := Stream_Recv - Length;

                  if Stream_Recv < 0 then
                     A.Window_Error := True;

                  elsif Stream_Recv = 0 and then not A.Done then
                     WU.Create (SID, Default_Window).Send (Sock.all);
                     Stream_Recv := Default_Window;
                  end if;
               end if;
            end;

         when K_GoAway =>
            A.Error := To_Unbounded_String
              ("GOAWAY " & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
            A.Done := True;

         when K_RST_Stream =>
            A.Error := To_Unbounded_String
              ("RST_STREAM "
               & HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
            A.Done := True;

         when others =>
            null;
      end case;
   end Process_Frame;

   ----------------
   -- Put_Answer --
   ----------------

   procedure Put_Answer (A : Answer; With_Content : Boolean := True) is
   begin
      if A.Error /= Null_Unbounded_String then
         Put_Line ("   error: " & To_String (A.Error));
      else
         Put ("   status=" & A.Headers.Get (":status"));

         if With_Content then
            Put (" content=""" & To_String (A.Content) & '"');
         end if;

         New_Line;
      end if;
   end Put_Answer;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request
     (SID       : HTTP2.Stream_Id;
      Method    : String;
      Path      : String;
      Body_Size : Natural := 0)
   is
      List : AWS.Headers.List;
   begin
      List.Add (":method", Method);
      List.Add (":scheme", "http");
      List.Add (":path", Path);
      List.Add (":authority", "localhost");

      if Body_Size > 0 then
         List.Add ("content-type", MIME.Application_Octet_Stream);
         List.Add ("content-length", Utils.Image (Body_Size));
      end if;

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag
                  or (if Body_Size = 0
                      then HTTP2.Frame.End_Stream_Flag
                      else 0)).Send (Sock.all);
   end Send_Request;

   --------------------------
   -- Test_Client_Frames --
   --------------------------

   procedure Test_Client_Frames is
      Size : constant := 20_000;
      A    : Answer;
   begin
      Put_Line
        ("client DATA frame of" & Size'Image
         & " bytes, server maximum frame size" & Server_Frame_Size'Image);

      --  The client sends the default maximum frame size, this does not
      --  limit the frames it can send to the server.

      Open (FS.Set'[1 => (FS.MAX_FRAME_SIZE, 16_384)]);

      Send_Request (1, "POST", "/upload", Body_Size => Size);

      HTTP2.Frame.Data.Create
        (1, new Stream_Element_Array'(1 .. Size => 16#61#),
         End_Stream => True).Send (Sock.all);

      A := Get_Answer (1);
      Put_Answer (A);
      Close;
   end Test_Client_Frames;

   ------------------------
   -- Test_Header_Tables --
   ------------------------

   procedure Test_Header_Tables is
      Count : constant := 8;
      A     : Answer;
      SID   : HTTP2.Stream_Id := 1;
   begin
      Put_Line
        ("client header table size of 65536,"
         & Count'Image & " answers with large headers");

      Open (FS.Set'[1 => (FS.HEADER_TABLE_SIZE, 65_536)]);

      for K in 1 .. Count loop
         Send_Request (SID, "GET", "/hdr?n=" & Utils.Image (Natural (K)));
         A := Get_Answer (SID);

         if A.Error /= Null_Unbounded_String then
            Put_Line ("   answer" & K'Image & ": " & To_String (A.Error));
            exit;

         elsif K = Count then
            Put_Line
              ("   last answer x-const=" & A.Headers.Get ("x-const")
               & " x-big length="
               & Utils.Image
                   (Natural'(String'(A.Headers.Get ("x-big"))'Length)));
         end if;

         SID := SID + 2;
      end loop;

      Close;

      Put_Line ("client header table size of 0");

      Open (FS.Set'[1 => (FS.HEADER_TABLE_SIZE, 0)]);
      Send_Request (1, "GET", "/hdr?n=1");
      A := Get_Answer (1);
      Put_Answer (A);
      Put_Line
        ("   decoder table maximum size:" & Dec_Table.Max_Size'Image);
      Close;
   end Test_Header_Tables;

   ---------------------
   -- Test_No_Streams --
   ---------------------

   procedure Test_No_Streams is
   begin
      Put_Line ("client maximum concurrent streams of 0");

      --  This limits the number of streams the server can open, not the
      --  number of streams the client can open.

      Open (FS.Set'[1 => (FS.MAX_CONCURRENT_STREAMS, 0)]);

      Send_Request (1, "GET", "/");
      Put_Answer (Get_Answer (1));
      Close;
   end Test_No_Streams;

   ------------------------
   -- Test_Server_Frames --
   ------------------------

   procedure Test_Server_Frames is
      Size : constant := 100_000;
      A    : Answer;
   begin
      Put_Line
        ("server answer of" & Size'Image
         & " bytes, client with default settings");

      Open (FS.Set'(1 .. 0 => <>));

      Send_Request
        (1, "GET", "/data?size=" & Utils.Image (Natural'(Size)));
      A := Get_Answer (1);

      if A.Error /= Null_Unbounded_String then
         Put_Answer (A);
      else
         Put_Line
           ("   received" & Length (A.Content)'Image & " bytes,"
            & " largest frame within the default size: "
            & Boolean'Image (A.Largest_Frame <= 16_384)
            & ", stream window respected: "
            & Boolean'Image (not A.Window_Error));
      end if;

      Close;
   end Test_Server_Frames;

   -----------------
   -- Test_Upload --
   -----------------

   procedure Test_Upload is
      Size       : constant := 200_000;
      Frame_Size : constant := 16_384;
      Sent       : Natural := 0;
      A          : Answer;
   begin
      Put_Line
        ("client upload of" & Size'Image
         & " bytes, server initial window size" & Server_Window'Image);

      Open (FS.Set'(1 .. 0 => <>));

      Send_Request (1, "POST", "/upload", Body_Size => Size);

      while Sent < Size loop
         declare
            Length : constant Natural :=
                       Natural'Min (Frame_Size, Size - Sent);
         begin
            while Integer'Min (Send_Stream_Window, Send_Conn_Window)
              < Length
            loop
               Process_Frame (1, A);
            end loop;

            HTTP2.Frame.Data.Create
              (1, new Stream_Element_Array'(1 .. Stream_Element_Offset
                                                   (Length) => 16#61#),
               End_Stream => Sent + Length = Size).Send (Sock.all);

            Sent := Sent + Length;
            Send_Stream_Window := Send_Stream_Window - Length;
            Send_Conn_Window := Send_Conn_Window - Length;
         end;
      end loop;

      A := Get_Answer (1);
      Put_Answer (A);
      Put_Line ("   window overflow: " & Boolean'Image (Window_Overflow));
      Close;
   end Test_Upload;

begin
   Config.Set.Server_Name (CNF, "H2 settings endpoints");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);
   Config.Set.HTTP2_Max_Frame_Size (CNF, Server_Frame_Size);
   Config.Set.HTTP2_Initial_Window_Size (CNF, Server_Window);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Test_Server_Frames;
   Test_Client_Frames;
   Test_No_Streams;
   Test_Upload;
   Test_Header_Tables;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Settings_Endpoints;
