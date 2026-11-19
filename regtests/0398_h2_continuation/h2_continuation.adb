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

--  Check HTTP/2 requests whose header block is split into a HEADERS frame and
--  CONTINUATION frames. The END_STREAM flag is carried by the HEADERS frame,
--  the stream is only half-closed at the end of the header block when this
--  flag is set (RFC 7540 8.1). A request with a body must not be closed when
--  its header block ends.
--
--  The requests are sent using a minimal HTTP/2 client building the frames.

with Ada.Exceptions;
with Ada.Streams;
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
with AWS.Translator;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Continuation;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Continuation is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use type HTTP2.Frame.Flags_Type;
   use all type HTTP2.Frame.Kind_Type;

   Big_Count : constant := 4;
   Big_Size  : constant := 6_000;
   --  Four headers of 6_000 bytes, more than the maximum frame size

   Big_Value : constant String := Strings.Fixed."*" (Big_Size, 'v');

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   --  Raw client HTTP/2 connection state

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;
   Dec_Table : aliased HTTP2.HPACK.Table.Object;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      Headers : constant AWS.Headers.List := AWS.Status.Header (Request);
      Found   : Natural := 0;
   begin
      for K in 1 .. Big_Count loop
         if Headers.Get ("x-big-" & Strings.Fixed.Trim (K'Image, Strings.Left))
           = Big_Value
         then
            Found := Found + 1;
         end if;
      end loop;

      Put_Line
        ("   callback " & AWS.Status.Method (Request)
         & " big headers=" & Found'Image
         & " body=""" & To_String (AWS.Status.Binary_Data (Request)) & '"');

      return Response.Build (MIME.Text_Plain, "ok");
   end CB;

   -----------------
   -- Big_Headers --
   -----------------

   function Big_Headers return AWS.Headers.List is
      List : AWS.Headers.List;
   begin
      for K in 1 .. Big_Count loop
         List.Add
           ("x-big-" & Strings.Fixed.Trim (K'Image, Strings.Left),
            Big_Value);
      end loop;

      return List;
   end Big_Headers;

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

   --------------
   -- Raw_Send --
   --------------

   procedure Raw_Send
     (Label : String; SID : HTTP2.Stream_Id; Method : String; Data : String)
   is
      First  : AWS.Headers.List;
      Status : Unbounded_String;
      Answer : Unbounded_String;
      Done   : Boolean := False;
   begin
      Put_Line (Label);

      First.Add (":method", Method);
      First.Add (":scheme", "http");
      First.Add (":path", "/");
      First.Add (":authority", "localhost");

      --  The END_STREAM flag is set on the HEADERS frame if there is no body

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, SID, First,
         Flags => (if Data = "" then HTTP2.Frame.End_Stream_Flag else 0))
        .Send (Sock.all);

      --  One CONTINUATION frame per large header to stay below the maximum
      --  frame size.

      declare
         Big : constant AWS.Headers.List := Big_Headers;
      begin
         for K in 1 .. Big.Count loop
            declare
               One : AWS.Headers.List;
            begin
               One.Add (Big.Get_Name (K), Big.Get_Value (K));

               HTTP2.Frame.Continuation.Create
                 (Enc_Table'Access, Settings'Access, SID, One,
                  End_Headers => K = Big.Count).Send (Sock.all);
            end;
         end loop;
      end;

      if Data /= "" then
         HTTP2.Frame.Data.Create
           (SID,
            new Stream_Element_Array'(Translator.To_Stream_Element_Array (Data)),
            End_Stream => True).Send (Sock.all);
      end if;

      --  Read the answer

      while not Done loop
         declare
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

               when K_Headers =>
                  declare
                     List : constant AWS.Headers.List :=
                              Decode_Headers
                                (HTTP2.Frame.Headers.Object (Frame));
                  begin
                     if Frame.Stream_Id = SID then
                        Status := To_Unbounded_String (List.Get (":status"));
                        Done := End_Stream;
                     end if;
                  end;

               when K_Data =>
                  if Frame.Stream_Id = SID then
                     Append
                       (Answer, HTTP2.Frame.Data.Object (Frame).Payload);
                     Done := End_Stream;
                  end if;

               when K_RST_Stream =>
                  Put_Line
                    ("   RST_STREAM "
                     & HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
                  Done := True;

               when K_GoAway =>
                  Put_Line
                    ("   GOAWAY "
                     & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                  Done := True;

               when others =>
                  null;
            end case;
         end;
      end loop;

      Put_Line
        ("   status=" & To_String (Status)
         & " body=""" & To_String (Answer) & '"');
   end Raw_Send;

begin
   Config.Set.Server_Name (CNF, "H2 continuation");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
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

   Raw_Send ("raw POST, header block split, with body", 1, "POST", "hello");
   Raw_Send ("raw GET, header block split, no body", 3, "GET", "");

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Continuation;
