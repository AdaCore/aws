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

--  Check that Upload_Size_Limit is enforced over HTTP/2 for standard and SOAP
--  requests, with and without a content-length header.
--
--  The AWS client always sends a content-length header over HTTP/2, so this
--  test uses a minimal HTTP/2 client built directly on top of the frame
--  packages. All requests are sent over the same connection to check that a
--  rejected upload does not close it.
--
--  After each answer a PING is sent and frames are read until the PING ACK is
--  received. As the server sends a PING ACK before the other frames waiting
--  to be sent (RFC 7540 6.7), the RST_STREAM sent by the server to stop an
--  upload may be received after it. In this case frames are also read until
--  this RST_STREAM is received. This makes the output deterministic.
--
--  The second part uses the AWS client with bodies larger than the initial
--  flow-control window. In this case the server answers while the client is
--  still sending the body.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Ping;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;

procedure H2_Upload_Limit_Stream is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Fixed;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   Limit      : constant := 1_024;
   Chunk_Size : constant := 1_000;

   type Kind_Type is (Standard, SOAP, Form);

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --  Client side HTTP/2 connection state

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;
   Dec_Table : aliased HTTP2.HPACK.Table.Object;
   Next_SID  : HTTP2.Stream_Id := 1;

   Conn_Window   : Integer := 65_535;
   --  Connection level flow-control window for sending DATA frames

   --  Current request state

   Current     : HTTP2.Stream_Id := 0;
   Done        : Boolean := False;
   Status_Code : Unbounded_String;
   Content     : Unbounded_String;
   Reset       : Unbounded_String;
   Pong        : Boolean := False;
   Closed      : Boolean := False;
   --  Set when the server has terminated the connection (GOAWAY)

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI    : constant String := AWS.Status.URI (Request);
      Is_Up  : constant Boolean := AWS.Status.Is_Body_Uploaded (Request);
      Length : constant Stream_Element_Count :=
                 (if Is_Up
                  then AWS.Status.Binary_Size (Request)
                  else 0);
   begin
      Put_Line
        ("   callback " & URI
         & " soap=" & AWS.Status.Is_SOAP (Request)'Image
         & " uploaded=" & Is_Up'Image
         & " length=" & Utils.Image (Length));

      if not Is_Up then
         if URI = "/continue" then
            return Response.Continue;
         else
            return Response.Build
              (MIME.Text_Plain, "rejected by callback",
               Status_Code => Messages.S413);
         end if;
      end if;

      return Response.Build
        (MIME.Text_Plain, "received" & Length'Image & " bytes");
   end CB;

   ---------------------
   -- Decode_Headers --
   ---------------------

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
               Settings.Set
                 (HTTP2.Frame.Settings.Object (Frame).Values);
               HTTP2.Frame.Settings.Ack.Send (Sock.all);
            end if;

         when K_Window_Update =>
            if Frame.Stream_Id = 0 then
               Conn_Window := Conn_Window
                 + Integer
                     (HTTP2.Frame.Window_Update.Object
                        (Frame).Size_Increment);
            end if;

         when K_Ping =>
            if Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
               Pong := True;
            end if;

         when K_Headers =>
            if Frame.Stream_Id = Current then
               Status_Code := To_Unbounded_String
                 (Decode_Headers
                    (HTTP2.Frame.Headers.Object (Frame)).Get (":status"));
               Done := Done or else End_Stream;
            else
               Put_Line ("   unexpected HEADERS on stream"
                         & Frame.Stream_Id'Image);
            end if;

         when K_Data =>
            if Frame.Stream_Id = Current then
               Append (Content, HTTP2.Frame.Data.Object (Frame).Payload);
               Done := Done or else End_Stream;
            else
               Put_Line ("   unexpected DATA on stream"
                         & Frame.Stream_Id'Image);
            end if;

         when K_RST_Stream =>
            if Frame.Stream_Id = Current then
               Reset := To_Unbounded_String
                 (HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
               Done := True;
            else
               Put_Line ("   unexpected RST_STREAM on stream"
                         & Frame.Stream_Id'Image);
            end if;

         when K_GoAway =>
            declare
               G : constant HTTP2.Frame.GoAway.Object :=
                     HTTP2.Frame.GoAway.Object (Frame);
            begin
               Put_Line ("   GOAWAY " & G.Error'Image
                         & " last stream" & G.Last_Stream_Id'Image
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
   -- Client_Post --
   ----------------

   procedure Client_Post
     (Connection : in out AWS.Client.HTTP_Connection;
      Label      : String;
      Kind       : Kind_Type;
      Path       : String;
      Size       : Positive)
   is
      Data    : constant Stream_Element_Array
                  (1 .. Stream_Element_Offset (Size)) :=
                    [others => Character'Pos ('y')];
      Headers : AWS.Client.Header_List;
      R       : Response.Data;
   begin
      Put_Line (Label);

      if Kind = SOAP then
         Headers.Add (Messages.SOAPAction_Token, "sayHello");
      end if;

      AWS.Client.Post
        (Connection, R, Data,
         Content_Type => (if Kind = SOAP then MIME.Text_XML
                          else MIME.Text_Plain),
         URI          => Path,
         Headers      => Headers);

      Put_Line
        ("   status=" & Messages.Image (Response.Status_Code (R))
         & " body=""" & Response.Message_Body (R) & '"');
   end Client_Post;

   ----------
   -- Send --
   ----------

   procedure Send
     (Label          : String;
      Kind           : Kind_Type;
      Path           : String;
      Size           : Positive;
      Content_Length : Boolean)
   is
      SID     : constant HTTP2.Stream_Id := Next_SID;
      List    : AWS.Headers.List;
      Sent    : Natural := 0;
   begin
      Put_Line (Label);

      Current := SID;
      Done    := False;
      Pong    := False;
      Status_Code := Null_Unbounded_String;
      Content     := Null_Unbounded_String;
      Reset       := Null_Unbounded_String;
      Next_SID    := Next_SID + 2;

      List.Add (":method", "POST");
      List.Add (":scheme", "http");
      List.Add (":path", Path);
      List.Add (":authority", "localhost");

      if Kind = SOAP then
         List.Add ("content-type", MIME.Text_XML);
         List.Add ("soapaction", "sayHello");
      else
         List.Add
           ("content-type",
            (if Kind = Form
             then MIME.Application_Form_Data
             else MIME.Text_Plain));
      end if;

      if Content_Length then
         List.Add ("content-length", Utils.Image (Size));
      end if;

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, List,
         Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock.all);

      --  Send the body in DATA frames of Chunk_Size bytes, stop sending as
      --  soon as the server has answered or reset the stream.

      while Sent < Size and then not Done loop
         declare
            Len  : constant Positive := Natural'Min (Chunk_Size, Size - Sent);
            Last : constant Boolean := Sent + Len = Size;
         begin
            while Conn_Window < Len loop
               Process_Frame;
            end loop;

            HTTP2.Frame.Data.Create
              (SID,
               (if Kind = Form
                then new Stream_Element_Array'
                           (Translator.To_Stream_Element_Array
                              (Len / 4 * "a=1&"))
                else new Stream_Element_Array'
                           (1 .. Stream_Element_Offset (Len)
                            => Character'Pos ('x'))),
               End_Stream => Last).Send (Sock.all);

            Conn_Window := Conn_Window - Len;
            Sent := Sent + Len;
         end;
      end loop;

      --  Read the answer

      while not Done loop
         Process_Frame;
      end loop;

      --  The connection has been terminated by the server

      if Closed then
         return;
      end if;

      --  Synchronize with the server to read any RST_STREAM for this stream

      HTTP2.Frame.Ping.Create.Send (Sock.all);

      while not Pong loop
         Process_Frame;
      end loop;

      --  The server resets the stream once the response is sent if it has
      --  rejected the upload before the end of the request body (RFC 7540
      --  8.1): when receiving the headers if the content-length is above the
      --  limit, or when receiving the DATA frame exceeding the limit if this
      --  frame does not end the stream. The RST_STREAM may be received after
      --  the PING ACK, wait for it.

      declare
         Rejected_Before_End : constant Boolean :=
                                 To_String (Status_Code) = "413"
                                 and then
                                   (if Content_Length
                                    then Size > Limit
                                    else Chunk_Size * (Limit / Chunk_Size + 1)
                                           < Size);
      begin
         while Rejected_Before_End
           and then Reset = Null_Unbounded_String
           and then not Closed
         loop
            Process_Frame;
         end loop;
      end;

      Put_Line
        ("   status=" & To_String (Status_Code)
         & " body=""" & To_String (Content) & '"'
         & (if Reset = Null_Unbounded_String
            then ""
            else " RST_STREAM " & To_String (Reset)));
   end Send;

begin
   Config.Set.Server_Name (CNF, "H2 upload limit stream");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Upload_Size_Limit (CNF, Limit);
   Config.Set.Max_POST_Parameters (CNF, 4);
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

   Send ("standard, no length, below limit", Standard, "/", 500, False);
   Send ("standard, no length, above limit", Standard, "/", 20_000, False);
   Send ("standard, no length, after reject", Standard, "/", 500, False);

   Send ("standard, length, above limit", Standard, "/", 20_000, True);
   Send ("standard, length, above limit, continue",
         Standard, "/continue", 5_000, True);

   Send ("soap, no length, above limit", SOAP, "/soap", 20_000, False);
   Send ("soap, length, above limit", SOAP, "/soap", 20_000, True);

   --  Without content-length the body is dropped as soon as the limit is
   --  exceeded, the callback must not be called so it cannot accept a
   --  truncated body with Continue. This is also checked when the frame
   --  exceeding the limit is the last one (END_STREAM).

   Send ("standard, no length, above limit, continue",
         Standard, "/continue", 20_000, False);
   Send ("standard, no length, above limit, last frame",
         Standard, "/continue", 2_000, False);

   --  The four large bodies above are more than the initial connection
   --  window (65_535 bytes), this last request checks that the discarded
   --  data have been accounted for flow-control.

   Send ("standard, length, below limit", Standard, "/", 1_000, True);

   --  A form with 6 parameters is above Max_POST_Parameters and raises an
   --  exception while processing the request, this terminates the connection.
   --  The GOAWAY frame must report this request stream as the last one which
   --  might have been processed (RFC 7540 6.8), not the first stream.

   Send ("form, too many parameters", Form, "/", 24, True);

   Net.Shutdown (Sock.all);

   --  Same checks with the AWS client and large bodies, all requests are
   --  sent over the same connection.

   declare
      Connection : AWS.Client.HTTP_Connection;
   begin
      AWS.Client.Create
        (Connection, AWS.Server.Status.Local_URL (HTTP),
         Persistent   => True,
         Timeouts     => AWS.Client.Timeouts (Each => 10.0),
         HTTP_Version => HTTPv2);

      Client_Post
        (Connection, "client, standard, above limit", Standard, "/", 200_000);
      Client_Post
        (Connection, "client, standard, below limit", Standard, "/", 500);
      Client_Post
        (Connection, "client, standard, above limit, continue",
         Standard, "/continue", 200_000);
      Client_Post
        (Connection, "client, soap, above limit", SOAP, "/soap", 200_000);
      Client_Post
        (Connection, "client, standard, below limit", Standard, "/", 500);

      AWS.Client.Close (Connection);
   end;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Upload_Limit_Stream;
