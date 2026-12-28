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
--  Check the life-cycle of the HTTP/2 server streams (RFC 7540 5.1). The
--  server allows 5 concurrent streams, only the streams in the open or
--  half-closed states count toward this limit (RFC 7540 5.1.2):
--
--  - requests reset by the client before being complete;
--  - PRIORITY frames on idle streams, they do not open them;
--  - large answers reset by the client while being sent, the server must not
--    send any more frame on these streams (RFC 7540 6.4);
--  - frames received on streams closed for a long time: WINDOW_UPDATE and
--    RST_STREAM frames are ignored, a DATA frame is a STREAM_CLOSED error.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Settings;

procedure H2_Stream_Lifecycle is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock     : Net.Socket_Access;
   Settings : HTTP2.Connection.Object;
   SID      : HTTP2.Stream_Id;
   --  The next stream id to use

   type Result_Kind is (Answered, First_Data, Go_Away);

   function CB (Request : AWS.Status.Data) return Response.Data;

   procedure Open;
   --  Open a connection

   procedure Close;
   --  Close the connection

   procedure Send_Frame
     (Kind  : Stream_Element;
      Flags : Stream_Element;
      Id    : HTTP2.Stream_Id;
      Data  : Stream_Element_Array := [1 .. 0 => 0]);
   --  Send a frame

   procedure Send_Request (Path : String; End_Stream : Boolean := True);
   --  Send a request on stream SID

   function Wait
     (Id         : HTTP2.Stream_Id;
      First_Only : Boolean := False) return Result_Kind;
   --  Read the frames until the answer on stream Id is complete, or its first
   --  DATA frame received if First_Only is set, or a GOAWAY frame received.
   --  The frames of the other streams are discarded, the connection window
   --  is always restored.

   procedure Get (Label : String);
   --  Send a GET request on the next stream and output the result

   Last_Error : Unbounded_String;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      if AWS.Status.URI (Request) = "/big" then
         return Response.Build
           (MIME.Text_Plain, String'(1 .. 200_000 => 'x'));
      else
         return Response.Build (MIME.Text_Plain, "hello");
      end if;
   end CB;

   -----------
   -- Close --
   -----------

   procedure Close is
   begin
      Net.Shutdown (Sock.all);
      Net.Free (Sock);
   end Close;

   ---------
   -- Get --
   ---------

   procedure Get (Label : String) is
      Id : constant HTTP2.Stream_Id := SID;
   begin
      Send_Request ("/");

      case Wait (Id) is
         when Answered =>
            Put_Line ("   " & Label & ": answered");
         when others =>
            Put_Line ("   " & Label & ": " & To_String (Last_Error));
      end case;
   end Get;

   ----------
   -- Open --
   ----------

   procedure Open is
      New_Settings : HTTP2.Connection.Object;
   begin
      Settings := New_Settings;
      SID := 1;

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
      Id    : HTTP2.Stream_Id;
      Data  : Stream_Element_Array := [1 .. 0 => 0])
   is
      L : constant Natural := Data'Length;
      I : constant Natural := Natural (Id);
   begin
      Net.Buffered.Write
        (Sock.all,
         Stream_Element_Array'
           [0, Stream_Element (L / 256), Stream_Element (L mod 256),
            Kind, Flags,
            Stream_Element (I / 2 ** 24), Stream_Element (I / 2 ** 16 mod 256),
            Stream_Element (I / 256 mod 256), Stream_Element (I mod 256)]);
      Net.Buffered.Write (Sock.all, Data);
      Net.Buffered.Flush (Sock.all);
   end Send_Frame;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request (Path : String; End_Stream : Boolean := True) is
      --  :method GET or POST, :scheme http, :path (literal without indexing,
      --  indexed name), :authority localhost (indexed name)

      Method : constant Stream_Element :=
                 (if End_Stream then 16#82# else 16#83#);
      Block  : constant Stream_Element_Array :=
                 [Method, 16#86#, 16#04#, Stream_Element (Path'Length)]
                 & Stream_Element_Array'
                     (for C of Path => Character'Pos (C))
                 & Stream_Element_Array'[16#01#, 9]
                 & Stream_Element_Array'
                     (for C of String'("localhost") => Character'Pos (C));
   begin
      Send_Frame (1, (if End_Stream then 5 else 4), SID, Block);
      SID := SID + 2;
   end Send_Request;

   ----------
   -- Wait --
   ----------

   function Wait
     (Id         : HTTP2.Stream_Id;
      First_Only : Boolean := False) return Result_Kind is
   begin
      loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            case Frame.Kind is
               when K_Settings =>
                  if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                     HTTP2.Frame.Settings.Ack.Send (Sock.all);
                  end if;

               when K_GoAway =>
                  Last_Error := To_Unbounded_String
                    ("GOAWAY "
                     & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                  return Go_Away;

               when K_Headers =>
                  if Frame.Stream_Id = Id
                    and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
                  then
                     return Answered;
                  end if;

               when K_Data =>
                  --  Restore the connection window, the stream windows are
                  --  not restored, the large answers are reset.

                  declare
                     Length : constant Natural := Natural (Frame.Length);
                  begin
                     if Length > 0 then
                        Send_Frame
                          (8, 0, 0,
                           [0, 0, Stream_Element (Length / 256),
                            Stream_Element (Length mod 256)]);
                     end if;
                  end;

                  if Frame.Stream_Id = Id then
                     if First_Only then
                        return First_Data;
                     elsif Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
                        return Answered;
                     end if;
                  end if;

               when others =>
                  null;
            end case;
         end;
      end loop;

   exception
      when Net.Socket_Error =>
         Last_Error := To_Unbounded_String ("connection closed");
         return Go_Away;
   end Wait;

   Max_Streams : constant := 5;
   Count       : constant := 10;

   --  RST_STREAM payload: CANCEL error code

   Cancel_Code : constant Stream_Element_Array := [0, 0, 0, 8];

begin
   Config.Set.Server_Name (CNF, "H2 stream lifecycle");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);
   Config.Set.HTTP2_Max_Concurrent_Streams (CNF, Max_Streams);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Put_Line (Count'Image & " requests reset before their body");

   Open;

   for K in 1 .. Count loop
      declare
         Id : constant HTTP2.Stream_Id := SID;
      begin
         Send_Request ("/", End_Stream => False);
         Send_Frame (3, 0, Id, Cancel_Code);
      end;
   end loop;

   Get ("request");
   Close;

   Put_Line (Count'Image & " PRIORITY frames on idle streams");

   Open;

   for K in 1 .. Count loop
      Send_Frame (2, 0, SID, [0, 0, 0, 0, 16]);
      SID := SID + 2;
   end loop;

   Get ("request");
   Close;

   Put_Line (Max_Streams'Image & " large answers reset while being sent");

   Open;

   for K in 1 .. Max_Streams loop
      declare
         Id : constant HTTP2.Stream_Id := SID;
      begin
         Send_Request ("/big");

         if Wait (Id, First_Only => True) /= First_Data then
            Put_Line ("   answer" & K'Image & ": " & To_String (Last_Error));
         end if;

         Send_Frame (3, 0, Id, Cancel_Code);
      end;
   end loop;

   Get ("request");
   Close;

   Put_Line ("130 requests, then frames on closed streams");

   Open;

   for K in 1 .. 130 loop
      Send_Request ("/");

      if Wait (SID - 2) /= Answered then
         Put_Line ("   request" & K'Image & ": " & To_String (Last_Error));
         exit;
      end if;
   end loop;

   --  WINDOW_UPDATE and RST_STREAM frames on the first streams, closed for a
   --  long time, and on the last stream closed.

   Send_Frame (8, 0, 1, [0, 0, 1, 0]);
   Send_Frame (3, 0, 3, Cancel_Code);
   Send_Frame (8, 0, SID - 2, [0, 0, 1, 0]);
   Send_Frame (3, 0, SID - 2, Cancel_Code);

   Get ("request after WINDOW_UPDATE and RST_STREAM on closed streams");

   --  A DATA frame on the first stream

   Send_Frame (0, 1, 1, [1 => 16#61#]);

   if Wait (0) = Go_Away then
      Put_Line ("   DATA on a closed stream: " & To_String (Last_Error));
   end if;

   Close;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Stream_Lifecycle;
