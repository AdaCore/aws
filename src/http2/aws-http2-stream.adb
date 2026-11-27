------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                     Copyright (C) 2021-2026, AdaCore                     --
--                                                                          --
--  This library is free software;  you can redistribute it and/or modify   --
--  it under terms of the  GNU General Public License  as published by the  --
--  Free Software  Foundation;  either version 3,  or (at your  option) any --
--  later version. This library is distributed in the hope that it will be  --
--  useful, but WITHOUT ANY WARRANTY;  without even the implied warranty of --
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                    --
--                                                                          --
--  As a special exception under Section 7 of GPL version 3, you are        --
--  granted additional permissions described in the GCC Runtime Library     --
--  Exception, version 3.1, as published by the Free Software Foundation.   --
--                                                                          --
--  You should have received a copy of the GNU General Public License and   --
--  a copy of the GCC Runtime Library Exception along with this program;    --
--  see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see   --
--  <http://www.gnu.org/licenses/>.                                         --
--                                                                          --
--  As a special exception, if other files instantiate generics from this   --
--  unit, or you link this unit with other files to produce an executable,  --
--  this  unit  does not  by itself cause  the resulting executable to be   --
--  covered by the GNU General Public License. This exception does not      --
--  however invalidate any other reasons why the executable file  might be  --
--  covered by the  GNU Public License.                                     --
------------------------------------------------------------------------------

with Ada.Containers;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Continuation;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK;
with AWS.Server.Context;
with AWS.Messages;
with AWS.Response.Set;
with AWS.Status.Set;

package body AWS.HTTP2.Stream is

   use all type HTTP2.Frame.Kind_Type;

   procedure Parse_Headers
     (Self  : in out Object;
      Ctx   : Server.Context.Object;
      Apply : Boolean := True);
   --  Decode the header block in H_Frames and record the headers into the
   --  stream if Apply is True, otherwise they are only decoded to keep the
   --  header compression state and discarded.

   -----------------
   -- Append_Body --
   -----------------

   procedure Append_Body
     (Self : in out Object; Status : in out AWS.Status.Data) is
   begin
      --  With a Content-Encoding (gzip) the body is decoded while being
      --  stored, its size can then be far above the number of bytes received.
      --  The upload size limit is enforced on the decoded size too while
      --  decoding, unless the upload has been accepted by the user.

      if not Self.D_Frames.Is_Empty then
         AWS.Status.Set.Decoded_Size_Limit
           (Status,
            (if Self.Upload_State = Upload_Idle
             then Self.Upload_Size_Limit
             else Undefined_Length));
      end if;

      for F of Self.D_Frames loop
         pragma Assert (F.Kind = K_Data);
         Frame.Data.Object (F).Append (Status);
      end loop;

      --  The body is now in Status, the frames are not needed anymore

      Self.D_Frames.Clear;

      --  The whole body has been received, complete the decoding while the
      --  upload size limit is checked (all the decoded data must be checked
      --  against the limit, RFC 9110 15.5.14).

      AWS.Status.Set.Flush_Body (Status);

      AWS.Status.Set.Uploaded (Status);
   end Append_Body;

   procedure Append_Body
     (Self     : Object;
      Response : in out AWS.Response.Data) is
   begin
      if not Self.D_Frames.Is_Empty then
         AWS.Response.Set.Mode (Response, AWS.Response.Message);

         for F of Self.D_Frames loop
            pragma Assert (F.Kind = K_Data);

            Frame.Data.Object (F).Append (Response);
         end loop;
      end if;
   end Append_Body;

   ------------
   -- Create --
   ------------

   function Create
     (Sock                : not null Net.Socket_Access;
      Identifier          : Id;
      Window_Size         : Natural;
      Weight              : Byte_1 := Frame.Priority.Default_Weight;
      Receive_Window_Size : Natural := Default.HTTP2_Initial_Window_Size)
      return Object is
   begin
      return Self : Object := Object'
        (Sock                => Sock,
         Id                  => Identifier,
         State               => Idle,
         H_Frames            => Frame.List.Empty_List,
         D_Frames            => Frame.List.Empty_List,
         Headers             => AWS.Headers.Empty_List,
         Status              => <>,
         Response            => <>,
         Is_Ready            => False,
         Header_Found        => False,
         Upload_State        => Upload_Idle,
         Flow_Send_Window    => Window_Size,
         Flow_Receive_Window => Receive_Window_Size,
         Bytes_Sent          => 0,
         Weight              => Weight,
         Stream_Dependency   => 0,
         End_Stream          => False,
         Content_Length      => Undefined_Length,
         Bytes_Received      => 0,
         Upload_Size_Limit   => Undefined_Length,
         Reset_Sent          => False,
         Trailers            => False,
         Sent_End_Stream     => False,
         Header_Block_Size   => 0,
         Headers_Too_Large   => False,
         Released            => False,
         Invalid_Length      => False,
         Data_Flow           => Unknown,
         Error_Detail        => <>)
      do
         Self.Headers.Case_Sensitive (False);
      end return;
   end Create;

   ----------------------
   -- Is_Message_Ready --
   ----------------------

   function Is_Message_Ready (Self : Object) return Boolean is
   begin
      return Self.Is_Ready;
   end Is_Message_Ready;

   -------------------
   -- Parse_Headers --
   -------------------

   procedure Parse_Headers
     (Self  : in out Object;
      Ctx   : Server.Context.Object;
      Apply : Boolean := True)
   is
      L : Frame.List.Object renames Self.H_Frames;
      --  Complete header block (last frame must have the end of header flag
      --  set).

      function Parse_Header return AWS.Headers.List;
      --  Parse headers & continuation frames

      ------------------
      -- Parse_Header --
      ------------------

      function Parse_Header return AWS.Headers.List is

         I      : Stream_Element_Offset := 1; -- Current header data index
         EOH    : Boolean := False;           -- End Of Headers
         Length : Stream_Element_Count := 0;  -- Current header content length

         function End_Of_Stream return Boolean;

         function Next return Stream_Element;
         --  Get next element from current frame

         function End_Of_Stream return Boolean is (EOH);
         --  Returns true if end of headers found

         procedure Next_Frame with Inline;
         --  Move to the next frame with data if available, set EOH otherwise.
         --  A header block fragment can be empty (RFC 7540 6.2 and 6.10).

         function Content_Length
           (F : Frame.Object'Class) return Stream_Element_Count
         is
           (if F.Kind = K_Headers
            then Frame.Headers.Object (F).Content_Length
            else Frame.Continuation.Object (F).Content_Length);
         --  Length of the header block fragment of F

         ----------
         -- Next --
         ----------

         function Next return Stream_Element is
            F : constant Frame.Object'Class := L.First_Element;
            E : Stream_Element;
         begin
            if F.Kind = K_Headers then
               E := Frame.Headers.Object (F).Get (I);
            else
               E := Frame.Continuation.Object (F).Get (I);
            end if;

            I := @ + 1;

            if I > Length then
               L.Delete_First;
               Next_Frame;
            end if;

            return E;
         end Next;

         ----------------
         -- Next_Frame --
         ----------------

         procedure Next_Frame is
         begin
            while not L.Is_Empty
              and then Content_Length (L.First_Element) = 0
            loop
               L.Delete_First;
            end loop;

            EOH := L.Is_Empty;
            Length := (if EOH then 0 else Content_Length (L.First_Element));
            I := 1;
         end Next_Frame;

         function Get_Headers is new AWS.HTTP2.HPACK.Decode
           (End_Of_Stream => End_Of_Stream,
            Get_Byte      => Next);

      begin
         Next_Frame;
         return Get_Headers (Ctx.Tab_Dec, Ctx.Settings);
      end Parse_Header;

   begin
      if not Apply then
         begin
            declare
               Discarded : constant AWS.Headers.List := Parse_Header
                 with Unreferenced;
            begin
               null;
            end;
         exception
            when HPACK.Header_List_Too_Large =>
               --  The header list is discarded anyway
               null;
         end;

         return;
      end if;

      begin
         Self.Headers.Union (Parse_Header, Unique => False);
      exception
         when HPACK.Header_List_Too_Large =>
            --  The header block has been decoded but the header list is too
            --  large, it is discarded. The message must be answered with an
            --  error (RFC 7540 10.5.1).

            Self.Headers_Too_Large := True;
            return;
      end;

      --  The content-length and the upload size limit are only checked for
      --  the first header block, not for the trailers sent after the body
      --  (RFC 7540 8.1). Otherwise a decision already taken for the upload
      --  could be changed.

      if Self.Trailers then
         return;
      end if;

      declare
         Content_Length : constant String :=
                            Self.Headers.Get_Values
                              (Messages.Content_Length_Token);
      begin
         if Ctx.HTTP /= null then
            Self.Upload_Size_Limit :=
              Content_Length_Type
               (Server.Config (Ctx.HTTP.all).Upload_Size_Limit);
         end if;

         if Self.Headers.Exist (Messages.Content_Length_Token) then
            --  A content-length which is not a number makes the message
            --  malformed (RFC 7540 8.1.2.6 and RFC 9110 8.6), it is then
            --  handled as a message without length.

            Self.Content_Length :=
              AWS.Status.Set.Content_Length_Value (Content_Length);

            if Self.Content_Length < 0 then
               Self.Invalid_Length := True;
               Self.Content_Length := Undefined_Length;
            end if;

            if Ctx.HTTP /= null
              and then Self.Content_Length > Self.Upload_Size_Limit
            then
               Self.Upload_State := Upload_Oversize;
            end if;
         end if;
      end;
   end Parse_Headers;

   --------------------
   -- Received_Frame --
   --------------------

   procedure Received_Frame
     (Self  : in out Object;
      Ctx   : Server.Context.Object;
      Frame : HTTP2.Frame.Object'Class;
      Error : out Error_Codes)
   is
      use type Ada.Containers.Count_Type;

      Info : Error_Details renames Self.Error_Detail;

      procedure Handle_Priority (Priority : HTTP2.Frame.Priority.Payload);
      --  Handle priority information

      procedure Handle_Window_Update
        (Frame : HTTP2.Frame.Window_Update.Object);
      --  Handle frame window upade, record corresponding information in the
      --  stream and connection.

      ---------------------
      -- Handle_Priority --
      ---------------------

      procedure Handle_Priority (Priority : HTTP2.Frame.Priority.Payload) is
      begin
         Self.Weight := Priority.Weight;
         Self.Stream_Dependency := Priority.Stream_Dependency;
      end Handle_Priority;

      --------------------------
      -- Handle_Window_Update --
      --------------------------

      procedure Handle_Window_Update
        (Frame : HTTP2.Frame.Window_Update.Object)
      is
         Incr : constant Natural := Natural (Frame.Size_Increment);
      begin
         if Connection.Flow_Control_Window_Valid (Self.Flow_Send_Window, Incr)
         then
            Self.Flow_Send_Window := @ + Incr;
         else
            Error := HTTP2.C_Flow_Control_Error;
         end if;
      end Handle_Window_Update;

      Has_Prev_Frame : constant Boolean := Self.H_Frames.Length > 0;

      Was_Closed     : constant Boolean := Self.State = Closed;
      --  Set if the frame is received on a stream already closed, in which
      --  case the frame is only minimally processed (RFC 7540 5.1).

      End_Header     : constant Boolean :=
                         (Frame.Has_Flag (HTTP2.Frame.End_Headers_Flag));
      End_Stream     : constant Boolean :=
                         (Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag));

      Ends_Stream    : constant Boolean :=
                         (case Frame.Kind is
                             when K_Headers      =>
                               End_Stream and then End_Header,
                             when K_Continuation =>
                               End_Header and then Self.End_Stream,
                             when others         => End_Stream);
      --  The END_STREAM flag of a HEADERS frame takes effect at the end of
      --  its header block, the CONTINUATION frames being part of the HEADERS
      --  frame (RFC 7540 5.1 and 6.2).

   begin
      Self.Data_Flow := Receiving;

      Error := C_No_Error;
      Info  := Error_No_Details;

      --  A received frame must have an odd number

      if Self.Id /= 0 and then Self.Id mod 2 = 0 then
         Error := C_Protocol_Error;
         Info  := Error_Stream_Id_Even;
         return;
      end if;

      --  The frames of a header block are kept until the end of the block,
      --  the size of the block is limited to the local maximum header list
      --  size. A larger block is not processed, the connection is then
      --  closed (RFC 7540 10.5.1). This also protects against an endless
      --  flow of CONTINUATION frames.

      if Frame.Kind in K_Headers | K_Continuation then
         declare
            Limit  : constant Natural :=
                       Ctx.Settings.Max_Header_List_Size (Connection.Local);
            Length : constant Natural := Natural (Frame.Length);
         begin
            if Frame.Kind = K_Headers then
               Self.Header_Block_Size := 0;
            end if;

            if Length > Limit - Self.Header_Block_Size then
               Error := C_Enhance_Your_CALM;
               Info  := Error_Header_Block_Size;
               return;
            end if;

            Self.Header_Block_Size := @ + Length;
         end;
      end if;

      --  Handle Stream States - See RFC-7540 5.1

      case Self.State is
         when Idle =>
            case Frame.Kind is
               when K_Headers =>
                  Self.State := (if Ends_Stream
                                 then Half_Closed_Remote
                                 else Open);
               when K_Push_Promise =>
                  Self.State := Reserved_Remote;
               when K_Priority =>
                  null;
               when others =>
                  Error := C_Protocol_Error;
                  Info  := Error_From_Idle;
                  return;
            end case;

         when Open =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when others =>
                  --  All other frames are ok in the open state

                  if Ends_Stream then
                     Self.State := Half_Closed_Remote;
                  end if;
            end case;

         when Reserved_Local =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when others =>
                  if Ends_Stream then
                     Self.State := Half_Closed_Remote;
                  end if;
            end case;

         when Reserved_Remote =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when K_Priority | K_Headers =>
                  null;
               when others =>
                  Error := C_Protocol_Error;
                  Info  := Error_Reserved_Remote;
                  return;
            end case;

         when Half_Closed_Local =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when others =>
                  --  Any frame can be received in this state, the stream is
                  --  closed when a frame with END_STREAM is received (RFC
                  --  9113 5.1). On the client side this is the response
                  --  received after the request has been sent.

                  if Ends_Stream then
                     Self.State := Closed;
                  end if;
            end case;

         when Half_Closed_Remote =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when K_Data | K_Headers | K_Continuation =>
                  Error := C_Stream_Closed;
                  Info  := Error_Half_Closed_Remote;
                  return;
               when others =>
                  null;
            end case;

         when Closed =>
            case Frame.Kind is
               when K_Priority | K_RST_Stream =>
                  null;
               when K_Window_Update =>
                  --  Allowed for a short period of time
                  null;
               when K_Data | K_Headers | K_Continuation =>
                  --  If this endpoint has reset the stream, the peer may have
                  --  sent or enqueued frames before processing the RST_STREAM.
                  --  They must be minimally processed and discarded: the
                  --  header compression state is updated for header frames
                  --  and DATA frames are accounted for the connection
                  --  flow-control, see below (RFC 7540 4.3 and 5.1).

                  if not Self.Reset_Sent then
                     Error := C_Stream_Closed;
                     Info  := Error_Closed;
                     return;
                  end if;

                  if Frame.Kind /= K_Data then
                     Self.H_Frames.Append (Frame);

                     if End_Header then
                        Self.Parse_Headers (Ctx, Apply => False);
                     end if;

                     return;
                  end if;
               when others =>
                  Error := C_Stream_Closed;
                  Info  := Error_Closed;
                  return;
            end case;
      end case;

      --  Handle frame's content if needed

      if Has_Prev_Frame
        and then Self.H_Frames.Last_Element.Kind = K_Continuation
        and then Frame.Kind /= K_Continuation
      then
         Error := C_Protocol_Error;
         Info  := Error_No_Continuation;
         return;
      end if;

      case Frame.Kind is
         when K_Priority =>
            if Has_Prev_Frame
              and then not Self.H_Frames.Last_Element.Has_Flag
                             (HTTP2.Frame.End_Headers_Flag)
            then
               Error := C_Protocol_Error;
               Info  := Error_Priority;
               return;
            end if;

            Handle_Priority (HTTP2.Frame.Priority.Object (Frame).Get_Payload);

         when K_Window_Update =>
            if Has_Prev_Frame
              and then not Self.H_Frames.Last_Element.Has_Flag
                             (HTTP2.Frame.End_Headers_Flag)
            then
               Error := C_Protocol_Error;
               Info  := Error_Window_Update;
               return;
            end if;

            Handle_Window_Update (HTTP2.Frame.Window_Update.Object (Frame));

         when K_Headers =>
            if End_Stream then
               --  End_Stream flag in header frame spread it to last
               --  continuation frame in the header block.

               Self.End_Stream := True;
            end if;

            --  An header has already been sent, and so this header must
            --  have an end-stream flag.

            if not End_Stream and then Self.Header_Found then
               Error := C_Protocol_Error;
               Info  := Error_Headers;
               return;

            else
               Self.Trailers := Self.Header_Found;
               Self.Header_Found := True;
            end if;

            Self.H_Frames.Append (Frame);

            --  An header frame can have a priority chunk, handle it now

            if Frame.Has_Flag (HTTP2.Frame.Priority_Flag) then
               Handle_Priority
                 (HTTP2.Frame.Headers.Object (Frame).Get_Priority);
            end if;

            if End_Header then
               Self.Parse_Headers (Ctx);
            end if;

            --  For a message to be ready we at least need the stream to be in
            --  open state (i.e. it has received an header frame to open it).

            Self.Is_Ready := Self.State /= Idle
              and then End_Header and then End_Stream;

         when K_Continuation =>
            --  A continuation frame is only valid if following an header,
            --  push_promise or continuation frame.

            if not Has_Prev_Frame then
               Error := C_Protocol_Error;
               Info  := Error_Continuation;
               return;
            end if;

            Self.H_Frames.Append (Frame);

            if End_Header then
               Self.Parse_Headers (Ctx);
            end if;

            Self.Is_Ready := Self.State /= Idle
              and then End_Header
              and then (Self.End_Stream or else End_Stream);

         when K_Data =>
            declare
               package WU renames AWS.HTTP2.Frame.Window_Update;
               PL : constant Natural :=
                      HTTP2.Frame.Data.Object (Frame).Payload_Length;
               --  Length of the data, without the padding
               FL : constant Natural := Natural (Frame.Length);
               --  Length of the whole frame payload, with the padding
            begin
               Self.Bytes_Received := @ + Content_Length_Type (PL);

               --  Without a content-length header the size of the body is
               --  only known while receiving it. When the upload size limit
               --  is exceeded the body is dropped and the stream is marked as
               --  oversized, the server will then answer with an error. With
               --  a content-length header this is checked in Parse_Headers.

               if Self.Upload_State = Upload_Idle
                 and then not Was_Closed
                 and then Self.Content_Length = Undefined_Length
                 and then Self.Upload_Size_Limit /= Undefined_Length
                 and then Self.Bytes_Received > Self.Upload_Size_Limit
               then
                  Self.Upload_State := Upload_Oversize;
                  Self.D_Frames.Clear;
               end if;

               --  Data for an oversized or rejected upload are discarded but
               --  still accounted for the connection flow-control.

               if Self.Upload_State in Upload_Idle | Upload_Accepted
                 and then not Was_Closed
               then
                  Self.D_Frames.Append (Frame);
               end if;

               --  The entire DATA frame payload, including the padding, is
               --  accounted for the flow-control (RFC 7540 6.1). This
               --  ensures that the WINDOW_UPDATE frames below are sent when
               --  the peer windows are getting exhausted.

               Self.Flow_Receive_Window := @ - FL;
               Ctx.Settings.Update_Flow_Receive_Window (-FL);

               if Self.Flow_Receive_Window
                 < Positive (Ctx.Settings.Max_Frame_Size (Connection.Local))
                 and then Self.Upload_State in Upload_Idle | Upload_Accepted
                 and then not Was_Closed
               then
                  WU.Create
                    (Self.Id,
                     WU.Size_Increment_Type'Last
                     - WU.Size_Increment_Type (Self.Flow_Receive_Window))
                    .Send (Self.Sock.all);

                  Self.Flow_Receive_Window :=
                    Positive (WU.Size_Increment_Type'Last);
               end if;

               if Ctx.Settings.Flow_Receive_Window
                 < Positive (Ctx.Settings.Max_Frame_Size (Connection.Local))
               then
                  declare
                     Increment : constant WU.Size_Increment_Type :=
                       WU.Size_Increment_Type'Last
                       - WU.Size_Increment_Type
                           (Ctx.Settings.Flow_Receive_Window);
                  begin
                     WU.Create (0, Increment).Send (Self.Sock.all);

                     Ctx.Settings.Update_Flow_Receive_Window
                       (Positive (Increment));
                  end;
               end if;
            end;

            if Self.Content_Length /= Undefined_Length
              and then not Was_Closed
              and then
                (if End_Stream
                 then Self.Bytes_Received /= Self.Content_Length
                 else Self.Bytes_Received > Self.Content_Length)
            then
               Error := C_Protocol_Error;
               Info  := Error_Content_Length;
               return;
            end if;

            Self.Is_Ready := Self.State /= Idle and then End_Stream;

         when others =>
            null;
      end case;

      --  A request is malformed if its content-length is not the sum of its
      --  DATA frames payload (RFC 7540 8.1.2.6). This is checked above for
      --  the DATA frames, it must also be checked when the request is ended
      --  by a header block, for example a HEADERS frame with END_STREAM and
      --  a non zero content-length. This is not checked for a response which
      --  can have a content-length without payload (HEAD, 204, 304).

      if Ctx.HTTP /= null
        and then Frame.Kind in K_Headers | K_Continuation
        and then Ends_Stream
        and then not Was_Closed
        and then Self.Content_Length /= Undefined_Length
        and then Self.Bytes_Received /= Self.Content_Length
      then
         Error := C_Protocol_Error;
         Info  := Error_Content_Length;
      end if;
   end Received_Frame;

   -------------
   -- Release --
   -------------

   procedure Release (Self : in out Object) is
      Empty : AWS.Response.Data;
   begin
      Self.H_Frames.Clear;
      Self.D_Frames.Clear;
      Self.Headers.Reset;
      AWS.Status.Set.Reset (Self.Status);
      Self.Response := Empty;
      Self.Released := True;
   end Release;

   ----------------
   -- Send_Frame --
   ----------------

   procedure Send_Frame
     (Self  : in out Object;
      Frame : HTTP2.Frame.Object'Class)
   is
      End_Header : constant Boolean :=
                     (Frame.Has_Flag (HTTP2.Frame.End_Headers_Flag));
      End_Stream : constant Boolean :=
                     Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

      function Ends_Stream return Boolean is
        (case Frame.Kind is
            when K_Headers      => End_Stream and then End_Header,
            when K_Continuation => End_Header and then Self.Sent_End_Stream,
            when others         => End_Stream);
      --  The END_STREAM flag of a HEADERS frame takes effect at the end of its
      --  header block, the CONTINUATION frames being part of the HEADERS frame
      --  (RFC 7540 5.1 and 6.2). Sent_End_Stream is set below.

   begin
      Self.Data_Flow := Sending;

      Frame.Send (Self.Sock.all);

      if Frame.Kind = K_RST_Stream then
         Self.Reset_Sent := True;

      elsif Frame.Kind = K_Headers and then End_Stream then
         Self.Sent_End_Stream := True;
      end if;

      --  Handle Stream States - See RFC-7540 5.1

      case Self.State is
         when Idle =>
            case Frame.Kind is
               when K_Headers =>
                  --  Sending END_STREAM closes the local side of the stream
                  --  (RFC 7540 5.1). On the client side this is a request
                  --  without body.

                  Self.State := (if Ends_Stream
                                 then Half_Closed_Local
                                 else Open);
               when K_Push_Promise =>
                  Self.State := Reserved_Local;
               when K_Priority =>
                  null;
               when others =>
                  raise Protocol_Error with
                    Exception_Message (C_Protocol_Error, "stream state error");
            end case;

         when Open =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when others =>
                  --  All other frames are ok in the open state

                  if Ends_Stream then
                     Self.State := Half_Closed_Local;
                  end if;
            end case;

         when Reserved_Local =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when K_Headers =>
                  Self.State := Half_Closed_Remote;
               when others =>
                  null;
            end case;

         when Reserved_Remote =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when K_Priority | K_Headers =>
                  null;
               when others =>
                  raise Protocol_Error with
                    Exception_Message (C_Protocol_Error, "stream state error");
            end case;

         when Half_Closed_Local =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when others =>
                  null;
            end case;

         when Half_Closed_Remote =>
            case Frame.Kind is
               when K_RST_Stream =>
                  Self.State := Closed;
               when others =>
                  if Ends_Stream then
                     Self.State := Closed;
                  end if;
            end case;

         when Closed =>
            case Frame.Kind is
               when K_Priority =>
                  null;
               when others =>
                  null;
            end case;
      end case;

      --  Update stream's Flow Control Window

      if Frame.Kind = K_Data then
         Self.Flow_Send_Window := @ - Natural (Frame.Length);
         Self.Bytes_Sent := @ + Stream_Element_Count (Frame.Length);
      end if;
   end Send_Frame;

   -------------------------
   -- Set_Upgrade_Request --
   -------------------------

   procedure Set_Upgrade_Request (Self : in out Object) is
   begin
      Self.State     := Half_Closed_Remote;
      Self.Is_Ready  := True;
      Self.Data_Flow := Receiving;
   end Set_Upgrade_Request;

   --------------------------------
   -- Update_Flow_Control_Window --
   --------------------------------

   procedure Update_Flow_Control_Window
     (Self      : in out Object;
      Increment : Integer) is
   begin
      Self.Flow_Send_Window := @ + Increment;
   end Update_Flow_Control_Window;

   ---------------------
   -- Upload_Decision --
   ---------------------

   procedure Upload_Decision (Self : in out Object; Allow : Boolean) is
   begin
      Self.Upload_State := (if Allow
                            then Upload_Accepted
                            else Upload_Rejected);
   end Upload_Decision;

end AWS.HTTP2.Stream;
