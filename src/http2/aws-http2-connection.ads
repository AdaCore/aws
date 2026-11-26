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

pragma Ada_2022;

--  Support connection settings from settings & windows update frames

with AWS.Config;
with AWS.Default;

with AWS.HTTP2.Frame.List;
with AWS.HTTP2.Frame.Settings;
with AWS.Net;

package AWS.HTTP2.Connection is

   type Object is tagged private;

   Empty : constant Object;

   type Endpoint is (Local, Peer);
   --  The settings of both endpoints of the connection are recorded, they
   --  must not be mixed as each endpoint settings constrain the other
   --  endpoint (RFC 7540 6.5.1 and 6.5.2):
   --
   --    Local : the settings of this endpoint which are sent to the peer.
   --            They constrain what is received from the peer, for example
   --            the size of the frames or the number of streams it can open.
   --
   --    Peer  : the settings received from the peer. They constrain what is
   --            sent to the peer, for example the size of the frames or the
   --            initial flow-control window of the streams.

   procedure Set
     (Self   : in out Object;
      Config : AWS.Config.Object);
   --  Set the local settings using the configuration variables

   procedure Set
     (Self   : in out Object;
      Values : Frame.Settings.Set;
      From   : Endpoint := Peer);
   --  Record the settings of the given endpoint, by default the settings
   --  received from the peer in a SETTINGS frame.

   procedure Set
     (Self   : in out Object;
      Socket : Net.Socket_Type'Class);
   --  Record the peer settings from a SETTINGS frame read from Socket

   procedure Update_Flow_Control_Window
     (Self      : in out Object;
      Increment : Integer);
   --  Record the setting from window update frame

   procedure Update_Flow_Receive_Window
     (Self      : in out Object;
      Increment : Integer);
   --  Increment Flow_Receive_Window

   function Header_Table_Size
     (Self : Object; From : Endpoint) return Natural;
   --  The maximum size of the header compression table used by the given
   --  endpoint to decode the header blocks it receives.

   function Lowest_Peer_Header_Table_Size (Self : Object) return Natural;
   --  The lowest header table size received from the peer since the last
   --  call to Reset_Lowest_Peer_Header_Table_Size. The encoder must signal
   --  it if lower than the current size of its table (RFC 7541 4.2).

   procedure Reset_Lowest_Peer_Header_Table_Size (Self : in out Object);
   --  Reset the lowest header table size to the current peer setting

   function Enable_Push (Self : Object; From : Endpoint) return Boolean;
   --  Whether the push is supported

   function Max_Concurrent_Streams
     (Self : Object; From : Endpoint) return Natural;
   --  The maximum number of streams that the other endpoint can open
   --  simultaneously.

   function Initial_Window_Size
     (Self : Object; From : Endpoint) return Integer;
   --  The initial flow-control window of the streams for the data received
   --  by the given endpoint.

   function Max_Frame_Size
     (Self : Object; From : Endpoint) return Frame.Length_Type;
   --  The maximum size of the frame payload that the given endpoint is
   --  willing to receive.

   function Max_Header_List_Size
     (Self : Object; From : Endpoint) return Natural;
   --  The maximum size in bytes of the uncompressed headers list that the
   --  given endpoint is willing to receive.

   function Flow_Control_Window_Valid
     (Current, Increment : Integer) return Boolean with Inline;
   --  Returns True if an update of the control flow window by the size of
   --  Increment is still in range (not above max).

   function Flow_Control_Window (Self : Object) return Integer;
   --  The connection flow-control window for the data sent

   function Flow_Receive_Window (Self : Object) return Integer;
   --  The connection flow-control window for the data received

   procedure Handle_Control_Frame
     (Self             : in out Object;
      Frame            : HTTP2.Frame.Object'Class;
      Answers          : in out HTTP2.Frame.List.Object;
      Add_Flow_Control : out Integer;
      Error            : out HTTP2.Error_Codes)
     with Pre => Frame.Stream_Id = 0;
   --  Handle a control frame (Frame id = 0)

private

   type Settings_Set is array (Frame.Settings.Settings_Kind) of Natural;

   package S renames Frame.Settings;

   Local_Default_Values : constant Settings_Set :=
                            [S.HEADER_TABLE_SIZE      =>
                               Default.HTTP2_Header_Table_Size,
                             S.ENABLE_PUSH            =>
                               (if Default.HTTP2_Enable_Push then 1 else 0),
                             S.MAX_CONCURRENT_STREAMS =>
                               Default.HTTP2_Max_Concurrent_Streams,
                             S.INITIAL_WINDOW_SIZE    =>
                               Default.HTTP2_Initial_Window_Size,
                             S.MAX_FRAME_SIZE         =>
                               Default.HTTP2_Max_Frame_Size,
                             S.MAX_HEADER_LIST_SIZE   =>
                               Default.HTTP2_Max_Header_List_Size];
   --  The local settings, from the default configuration

   Peer_Default_Values : constant Settings_Set :=
                           [S.HEADER_TABLE_SIZE      => 4_096,
                            S.ENABLE_PUSH            => 1,
                            S.MAX_CONCURRENT_STREAMS => Natural'Last,
                            S.INITIAL_WINDOW_SIZE    => 65_535,
                            S.MAX_FRAME_SIZE         => 16_384,
                            S.MAX_HEADER_LIST_SIZE   => Natural'Last];
   --  The peer settings before its SETTINGS frame is received, the initial
   --  values defined by the protocol (RFC 7540 6.5.2), the unlimited values
   --  are set to the maximum.

   Initial_Connection_Window : constant := 65_535;
   --  The connection flow-control windows are not changed by the settings
   --  (RFC 7540 6.9.2).

   type Settings_Values is array (Endpoint) of Settings_Set;

   type Object is tagged record
      Values                     : Settings_Values :=
                                     [Local => Local_Default_Values,
                                      Peer  => Peer_Default_Values];
      Lowest_Peer_Table_Size     : Natural :=
                                     Peer_Default_Values (S.HEADER_TABLE_SIZE);
      Flow_Send_Window           : Integer := Initial_Connection_Window;
      Flow_Receive_Window        : Integer := Initial_Connection_Window;
   end record;


   Empty : constant Object :=
     (Values                  => [Local => Local_Default_Values,
                                 Peer   => Peer_Default_Values],
      Lowest_Peer_Table_Size  => Peer_Default_Values (S.HEADER_TABLE_SIZE),
      Flow_Send_Window        => Initial_Connection_Window,
      Flow_Receive_Window     => Initial_Connection_Window);

   function Header_Table_Size
     (Self : Object; From : Endpoint) return Natural
   is
     (Self.Values (From) (S.HEADER_TABLE_SIZE));

   function Lowest_Peer_Header_Table_Size (Self : Object) return Natural is
     (Self.Lowest_Peer_Table_Size);

   function Enable_Push (Self : Object; From : Endpoint) return Boolean is
     (Self.Values (From) (S.ENABLE_PUSH) /= 0);

   function Max_Concurrent_Streams
     (Self : Object; From : Endpoint) return Natural
   is
     (Self.Values (From) (S.MAX_CONCURRENT_STREAMS));

   function Initial_Window_Size
     (Self : Object; From : Endpoint) return Integer
   is
     (Self.Values (From) (S.INITIAL_WINDOW_SIZE));

   function Max_Frame_Size
     (Self : Object; From : Endpoint) return Frame.Length_Type
   is
     (Frame.Length_Type (Self.Values (From) (S.MAX_FRAME_SIZE)));

   function Max_Header_List_Size
     (Self : Object; From : Endpoint) return Natural
   is
     (Self.Values (From) (S.MAX_HEADER_LIST_SIZE));

   function Flow_Control_Window (Self : Object) return Integer is
     (Self.Flow_Send_Window);

   function Flow_Receive_Window (Self : Object) return Integer is
     (Self.Flow_Receive_Window);

end AWS.HTTP2.Connection;
