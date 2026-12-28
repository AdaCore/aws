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
--  Check that the HTTP/2 server enforces its maximum header list size (RFC
--  7540 6.5.2 and 10.5.1):
--
--  - a header block decoded into a header list above the limit (with
--    references to a large dynamic table entry) is answered with a 431
--    status, the header block must still be decoded to keep the header
--    compression state and the connection can still be used;
--  - the same request with a body is answered with a 431 status and the
--    stream is reset;
--  - a header block above the limit sent in CONTINUATION frames is not
--    accumulated forever, the connection is terminated.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Context;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;
with AWS.HTTP2.Stream;

procedure H2_Header_List_Size is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;
   Dec_Table : aliased HTTP2.HPACK.Table.Object;
   Ctx       : constant AWS.Server.Context.Object :=
                 (null, 1, Enc_Table'Access, Dec_Table'Access,
                  Settings'Access);

   function CB (Request : AWS.Status.Data) return Response.Data;

   function Integer_Bytes
     (Value : Natural;
      N     : Positive;
      First : Stream_Element) return Stream_Element_Array;
   --  Encode Value with a prefix of N bits, First being the first byte bits
   --  above the prefix (RFC 7541 5.1).

   function String_Bytes (Item : String) return Stream_Element_Array is
     (Integer_Bytes (Item'Length, 7, 0)
      & Stream_Element_Array'(for C of Item => Character'Pos (C)));
   --  A plain string literal (RFC 7541 5.2)

   procedure Open;
   --  Open a connection

   procedure Close;
   --  Close the connection

   procedure Send_Frame
     (Kind  : Stream_Element;
      Flags : Stream_Element;
      SID   : Stream_Element;
      Data  : Stream_Element_Array);
   --  Send a frame

   procedure Get_Answer (SID : HTTP2.Stream_Id; Wait_Reset : Boolean := False);
   --  Read the answer on stream SID and output it, if Wait_Reset is set the
   --  frames are read until a RST_STREAM is received on the stream.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      X_A : constant String :=
              AWS.Headers.Get (AWS.Status.Header (Request), "x-a");
   begin
      return Response.Build
        (MIME.Text_Plain,
         "ok x-a length=" & Utils.Image (Natural'(X_A'Length)));
   end CB;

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

   procedure Get_Answer
     (SID : HTTP2.Stream_Id; Wait_Reset : Boolean := False)
   is
      Stream  : HTTP2.Stream.Object := HTTP2.Stream.Create (Sock, SID, 65_535);
      Content : Unbounded_String;
      Done    : Boolean := False;
      Reset   : Boolean := False;
      Error   : HTTP2.Error_Codes;
   begin
      while not Done or else (Wait_Reset and then not Reset) loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            case Frame.Kind is
               when K_Settings =>
                  if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                     HTTP2.Frame.Settings.Ack.Send (Sock.all);
                  end if;

               when K_Headers | K_Continuation =>
                  if Frame.Stream_Id = SID then
                     Stream.Received_Frame (Ctx, Frame, Error);

                     if Frame.Kind = K_Headers
                       and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
                     then
                        Done := True;
                     end if;
                  end if;

               when K_Data =>
                  if Frame.Stream_Id = SID then
                     Append
                       (Content, HTTP2.Frame.Data.Object (Frame).Payload);
                     Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
                  end if;

               when K_RST_Stream =>
                  if Frame.Stream_Id = SID then
                     Put_Line
                       ("   RST_STREAM "
                        & HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
                     Reset := True;
                     Done := True;
                  end if;

               when K_GoAway =>
                  Put_Line ("   connection terminated");
                  return;

               when others =>
                  null;
            end case;
         end;

         if Done and then Content /= Null_Unbounded_String then
            Put_Line
              ("   status=" & Stream.Headers.Get (":status")
               & " content=""" & To_String (Content) & '"');
            Content := Null_Unbounded_String;
         end if;
      end loop;

   exception
      when Net.Socket_Error =>
         Put_Line ("   connection terminated");
   end Get_Answer;

   -------------------
   -- Integer_Bytes --
   -------------------

   function Integer_Bytes
     (Value : Natural;
      N     : Positive;
      First : Stream_Element) return Stream_Element_Array
   is
      Max    : constant Natural := 2 ** N - 1;
      V      : Natural := Value;
      Result : Stream_Element_Array (1 .. 8);
      Last   : Stream_Element_Offset := 1;
   begin
      if V < Max then
         return [1 => First or Stream_Element (V)];
      end if;

      Result (1) := First or Stream_Element (Max);
      V := V - Max;

      while V >= 128 loop
         Last := Last + 1;
         Result (Last) := Stream_Element (V mod 128 + 128);
         V := V / 128;
      end loop;

      Last := Last + 1;
      Result (Last) := Stream_Element (V);

      return Result (1 .. Last);
   end Integer_Bytes;

   ----------
   -- Open --
   ----------

   procedure Open is
      New_Settings : HTTP2.Connection.Object;
   begin
      Settings := New_Settings;
      Dec_Table.Clear;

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
      SID   : Stream_Element;
      Data  : Stream_Element_Array)
   is
      L : constant Natural := Data'Length;
   begin
      Net.Buffered.Write
        (Sock.all,
         Stream_Element_Array'
           [Stream_Element (L / 65_536), Stream_Element (L / 256 mod 256),
            Stream_Element (L mod 256),
            Kind, Flags, 0, 0, 0, SID]);
      Net.Buffered.Write (Sock.all, Data);
      Net.Buffered.Flush (Sock.all);
   end Send_Frame;

   K_Headers_Type      : constant := 1;
   K_Continuation_Type : constant := 9;
   End_Stream          : constant := 1;
   End_Headers         : constant := 4;

   --  :method GET, :scheme http, :path /

   Get_Request  : constant Stream_Element_Array := [16#82#, 16#86#, 16#84#];

   --  :method POST, :scheme http, :path /

   Post_Request : constant Stream_Element_Array := [16#83#, 16#86#, 16#84#];

   --  Literal header field with incremental indexing and a new name
   --  (RFC 7541 6.2.1), the entry is the most recent of the dynamic table,
   --  index 62, which is then referenced 3 times (RFC 7541 6.1).

   Big_Value    : constant String (1 .. 2_000) := [others => 'a'];

   Big_Header   : constant Stream_Element_Array :=
                    Stream_Element_Array'[1 => 16#40#]
                    & String_Bytes ("x-a") & String_Bytes (Big_Value);

   Ref_Header   : constant Stream_Element_Array := [1 => 16#80# + 62];

begin
   Config.Set.Server_Name (CNF, "H2 header list size");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);
   Config.Set.HTTP2_Max_Header_List_Size (CNF, 4_096);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Put_Line ("header list of about 8000 bytes from a block of 2000 bytes");

   Open;

   Send_Frame
     (K_Headers_Type, End_Headers + End_Stream, 1,
      Get_Request & Big_Header & Ref_Header & Ref_Header & Ref_Header);
   Get_Answer (1);

   Put_Line ("same connection, request with the large header once");

   Send_Frame
     (K_Headers_Type, End_Headers + End_Stream, 3, Get_Request & Ref_Header);
   Get_Answer (3);

   Put_Line ("same connection, too large header list with a body");

   Send_Frame
     (K_Headers_Type, End_Headers, 5,
      Post_Request & Ref_Header & Ref_Header & Ref_Header);
   Get_Answer (5, Wait_Reset => True);

   Put_Line ("same connection, request after the reset stream");

   Send_Frame (K_Headers_Type, End_Headers + End_Stream, 7, Get_Request);
   Get_Answer (7);

   Close;

   Put_Line ("header block of 20000 bytes in CONTINUATION frames");

   Open;

   declare
      Value : constant String (1 .. 20_000) := [others => 'b'];
      Block : constant Stream_Element_Array :=
                Get_Request & Stream_Element_Array'[1 => 16#40#]
                & String_Bytes ("x-b") & String_Bytes (Value);
      First : Stream_Element_Offset := Block'First;
      Last  : Stream_Element_Offset;
   begin
      Last := First + 999;
      Send_Frame (K_Headers_Type, End_Stream, 1, Block (First .. Last));

      while Last < Block'Last loop
         First := Last + 1;
         Last := Stream_Element_Offset'Min (First + 999, Block'Last);

         Send_Frame
           (K_Continuation_Type,
            (if Last = Block'Last then End_Headers else 0), 1,
            Block (First .. Last));
      end loop;

   exception
      when Net.Socket_Error =>
         --  The connection may be closed by the server while sending
         null;
   end;

   Get_Answer (1);
   Close;

   Put_Line ("new connection");

   Open;
   Send_Frame (K_Headers_Type, End_Headers + End_Stream, 1, Get_Request);
   Get_Answer (1);
   Close;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Header_List_Size;
