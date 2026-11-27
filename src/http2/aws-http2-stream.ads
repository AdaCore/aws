------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                    Copyright (C) 2021-2026, AdaCore                      --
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

with AWS.Default;
with AWS.Net;
limited with AWS.Server.Context;

with AWS.Headers;
with AWS.HTTP2.Frame;
with AWS.HTTP2.Frame.List;
with AWS.HTTP2.Frame.Priority;
with AWS.Response;
with AWS.Status;

package AWS.HTTP2.Stream is

   type State_Kind is (Idle, Reserved_Local, Reserved_Remote, Open,
                       Half_Closed_Local, Half_Closed_Remote, Closed);
   --  RFC 7540 5.1 Stream States

   type Upload_State_Kind is
     (Upload_Idle, Upload_Oversize, Upload_Accepted, Upload_Rejected);

   type Direction is (Unknown, Sending, Receiving);
   --  Stream data direction:
   --    Unknown   : the stream has not yet been used, state is Idle
   --    Sending   : some data have been sent to the stream
   --    Receiving : Soma data have been received from the stream

   type Error_Details is
     (Error_No_Details, Error_Stream_Id_Even, Error_From_Idle,
      Error_Reserved_Remote, Error_Half_Closed_Local, Error_Half_Closed_Remote,
      Error_Closed, Error_No_Continuation, Error_Continuation, Error_Priority,
      Error_Window_Update, Error_Headers, Error_Content_Length,
      Error_Header_Block_Size);

   type Object is tagged private;
   type Object_Access is access all Object'Class;

   Undefined : constant Object;

   subtype Content_Length_Type is
     Stream_Element_Offset range -1 .. Stream_Element_Offset'Last;

   Undefined_Length : constant Content_Length_Type := -1;

   function Is_Defined (Self : Object) return Boolean;

   function "<" (Left, Right : Object) return Boolean;

   subtype Id is Stream_Id;

   function Create
     (Sock                : not null Net.Socket_Access;
      Identifier          : Id;
      Window_Size         : Natural;
      Weight              : Byte_1 := Frame.Priority.Default_Weight;
      Receive_Window_Size : Natural := Default.HTTP2_Initial_Window_Size)
      return Object
     with Post => Create'Result.State = Idle
                  and then Create'Result.Is_Defined;
   --  Create a stream object for the given connection. Window_Size is the
   --  initial flow-control window for the data sent (from the peer
   --  settings), Receive_Window_Size the one for the data received (from the
   --  local settings sent to the peer).

   function State (Self : Object) return State_Kind
     with Pre => Self.Is_Defined;
   --  Return stream current state

   function Identifier (Self : Object) return Id
     with Pre => Self.Is_Defined;
   --  Returns stream identifier

   procedure Send_Frame
     (Self  : in out Object;
      Frame : HTTP2.Frame.Object'Class)
     with Pre => Self.Is_Defined and then Frame.Is_Defined;
   --  Send a frame to the stream. Possibly change the state of the stream or
   --  raise an exception if the flow is not correct.

   procedure Received_Frame
     (Self  : in out Object;
      Ctx   : Server.Context.Object;
      Frame : HTTP2.Frame.Object'Class;
      Error : out Error_Codes)
     with Pre => Self.Is_Defined and then Frame.Is_Defined;
   --  Record a stream being received for this stream. Possibly change the
   --  state of the stream or raise an exception if the flow is not correct.

   function Is_Message_Ready (Self : Object) return Boolean
     with Post => (if Is_Message_Ready'Result then Self.State >= Open);
   --  Returns True if a message is ready on this stream

   procedure Append_Body
     (Self : in out Object; Status : in out AWS.Status.Data)
     with Pre => Self.Is_Defined and then Self.Is_Message_Ready;
   --  Append body to Status from stream's data frames, the data frames are
   --  then released.

   procedure Append_Body (Self : Object; Response : in out AWS.Response.Data)
     with Pre => Self.Is_Defined; --  and then Self.Is_Message_Ready;
   --  Append body to Response from stream's data frames

   function Headers (Self : Object) return AWS.Headers.List
     with Pre => Self.Is_Defined;
   --  Returns headers taken from stream

   function Priority (Self : Object) return Byte_1
     with Pre => Self.Is_Defined;
   --  Returns the assigned stream priority

   function Flow_Control_Window (Self : Object) return Integer
     with Pre => Self.Is_Defined;
   --  Return the current window size for this frame (set by the routine below)

   procedure Update_Flow_Control_Window
     (Self      : in out Object;
      Increment : Integer)
     with Pre => Self.Is_Defined;
   --  Set the window size for this frame (set via the Window_Update frame)

   function Content_Length (Self : Object) return Content_Length_Type
     with Pre => Self.Is_Defined;
   --  Returns the content length of the stream

   function Bytes_Sent (Self : Object) return Stream_Element_Count
     with Pre => Self.Is_Defined;
   --  Number of payload bytes send over this stream

   function Bytes_Received (Self : Object) return Stream_Element_Count
     with Pre => Self.Is_Defined;
   --  Number of payload bytes received over this stream

   function Status (Self : Object) return not null access AWS.Status.Data
     with Pre => Self.Is_Defined;

   function Response (Self : Object) return not null access AWS.Response.Data
     with Pre => Self.Is_Defined;

   function Data_Flow (Self : Object) return Direction
     with Pre  => Self.Is_Defined,
          Post => Data_Flow'Result = Unknown or else Self.State /= Idle;
   --  Current stream direction

   function Upload_State (Self : Object) return Upload_State_Kind
     with Pre => Self.Is_Defined;
   --  Returns current upload state

   procedure Upload_Decision (Self : in out Object; Allow : Boolean)
     with Pre => Self.Is_Defined;
   --  Set Upload_State to Upload_Accepted or Upload_Rejected depend on Allow
   --  parameter.

   function Error_Detail (Self : Object) return Error_Details
     with Pre => Self.Is_Defined;
   --  Returns error detail

   procedure Set_Upgrade_Request (Self : in out Object)
     with Pre  => Self.Is_Defined and then Self.State = Idle,
          Post => Self.State = Half_Closed_Remote;
   --  The stream is used to answer the HTTP/1.1 request upgraded to HTTP/2,
   --  it is half-closed (remote) as the request has been received (RFC 7540
   --  3.2).

   procedure Release (Self : in out Object)
     with Pre  => Self.Is_Defined,
          Post => Self.Is_Released;
   --  Release the resources used by the stream (headers, body, status and
   --  response). The stream state is kept, this is used for a stream which
   --  is closed and whose response has been sent.

   function Is_Released (Self : Object) return Boolean
     with Pre => Self.Is_Defined;
   --  Returns True if Release has been called for the stream

   function Has_Invalid_Content_Length (Self : Object) return Boolean
     with Pre => Self.Is_Defined;
   --  Returns True if the content-length header received is not valid, the
   --  message is then malformed.

   function Headers_Too_Large (Self : Object) return Boolean
     with Pre => Self.Is_Defined;
   --  Returns True if a header list received is larger than the local
   --  maximum header list size, the headers have then been discarded.

private

   type Object is tagged record
      Sock                : AWS.Net.Socket_Access;
      Id                  : Stream.Id            := 0;
      State               : State_Kind           := Idle;
      H_Frames            : Frame.List.Object; -- Header frames
      D_Frames            : Frame.List.Object; -- Data frames
      Headers             : AWS.Headers.List;
      Status              : aliased AWS.Status.Data;
      Response            : aliased AWS.Response.Data;
      Is_Ready            : Boolean              := False;
      Header_Found        : Boolean              := False;
      Upload_State        : Upload_State_Kind    := Upload_Idle;
      Flow_Send_Window    : Integer              := 0;
      Flow_Receive_Window : Integer              := 0;
      Bytes_Sent          : Stream_Element_Count := 0;
      Weight              : Byte_1               := 0;
      Stream_Dependency   : HTTP2.Stream_Id      := 0;
      End_Stream          : Boolean              := False;
      Content_Length      : Content_Length_Type  := Undefined_Length;
      Bytes_Received      : Content_Length_Type  := 0;
      Data_Flow           : Direction            := Unknown;
      Error_Detail        : Error_Details        := Error_No_Details;
      Upload_Size_Limit   : Content_Length_Type  := 0;
      Reset_Sent          : Boolean              := False;
      Trailers            : Boolean              := False;
      Sent_End_Stream     : Boolean              := False;
      Header_Block_Size   : Natural              := 0;
      --  Size of the header block being received, HEADERS and CONTINUATION
      --  frames payload.
      Headers_Too_Large   : Boolean              := False;
      --  Set when a header list larger than the limit has been received
      Released            : Boolean              := False;
      --  Set when the stream resources have been released
      Invalid_Length      : Boolean              := False;
      --  Set when the content-length header received is not valid
      --  Set when a HEADERS frame with END_STREAM has been sent, the stream
      --  local side is closed at the end of its header block.
      --  Set when receiving a header block after the first one
      --  Set when a RST_STREAM frame has been sent on this stream
   end record;

   function "<" (Left, Right : Object) return Boolean is (Left.Id < Right.Id);

   Undefined : constant Object := (others => <>);

   function State (Self : Object) return State_Kind is (Self.State);

   function Identifier (Self : Object) return Id is (Self.Id);

   function Flow_Control_Window (Self : Object) return Integer is
     (Self.Flow_Send_Window);

   function Bytes_Sent (Self : Object) return Stream_Element_Count is
     (Self.Bytes_Sent);

   function Bytes_Received (Self : Object) return Stream_Element_Count is
     (Self.Bytes_Received);

   function Priority (Self : Object) return Byte_1 is
     (Self.Weight);

   function Headers (Self : Object) return AWS.Headers.List is
     (Self.Headers);

   function Status (Self : Object) return not null access AWS.Status.Data is
     (Self.Status'Unrestricted_Access);

   function Response (Self : Object) return not null access AWS.Response.Data
     is (Self.Response'Unrestricted_Access);

   function Is_Defined (Self : Object) return Boolean is (Self /= Undefined);

   function Data_Flow (Self : Object) return Direction is (Self.Data_Flow);

   function Upload_State (Self : Object) return Upload_State_Kind is
     (Self.Upload_State);

   function Error_Detail (Self : Object) return Error_Details is
     (Self.Error_Detail);

   function Headers_Too_Large (Self : Object) return Boolean is
     (Self.Headers_Too_Large);

   function Is_Released (Self : Object) return Boolean is
     (Self.Released);

   function Has_Invalid_Content_Length (Self : Object) return Boolean is
     (Self.Invalid_Length);

   function Content_Length (Self : Object) return Content_Length_Type is
     (Self.Content_Length);

end AWS.HTTP2.Stream;
