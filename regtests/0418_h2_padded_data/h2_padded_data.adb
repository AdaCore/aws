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

--  Check that the padding of the DATA frames received by the HTTP/2 server
--  is accounted for the flow-control (RFC 7540 6.1). The client sends a body
--  in padded DATA frames whose total length is above the initial windows,
--  while the data are far below. The client follows the flow-control rules
--  and waits for WINDOW_UPDATE frames when its windows are exhausted, the
--  server must send them for the upload to complete.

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
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;

procedure H2_Padded_Data is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Frame.Flags_Type;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   Frame_Count   : constant := 400;
   Frame_Length  : constant := 256;
   Padding       : constant := 254;
   --  Each frame contains the pad length, one byte of data and the padding

   Initial_Window : constant := 65_535;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;

   Stream_Window     : Integer := Initial_Window;
   Connection_Window : Integer := Initial_Window;
   Content           : Unbounded_String;
   Done              : Boolean := False;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build
        (MIME.Text_Plain,
         "received "
         & Utils.Image (Natural (AWS.Status.Binary_Size (Request)))
         & " bytes");
   end CB;

   -------------------
   -- Process_Frame --
   -------------------

   procedure Process_Frame is
      Frame : constant HTTP2.Frame.Object'Class :=
                HTTP2.Frame.Read (Sock.all, Settings);
   begin
      case Frame.Kind is
         when K_Settings =>
            if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
               HTTP2.Frame.Settings.Ack.Send (Sock.all);
            end if;

         when K_Window_Update =>
            declare
               Increment : constant Integer :=
                             Integer
                               (HTTP2.Frame.Window_Update.Object
                                  (Frame).Size_Increment);
            begin
               if Frame.Stream_Id = 0 then
                  Connection_Window := Connection_Window + Increment;
               else
                  Stream_Window := Stream_Window + Increment;
               end if;
            end;

         when K_Headers =>
            Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

         when K_Data =>
            Append (Content, HTTP2.Frame.Data.Object (Frame).Payload);
            Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

         when others =>
            null;
      end case;
   end Process_Frame;

   List : AWS.Headers.List;

begin
   Config.Set.Server_Name (CNF, "H2 padded data");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (5.0);

   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.Set'
        [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, Initial_Window)])
     .Send (Sock.all);

   Put_Line
     ("upload of" & Frame_Count'Image & " padded DATA frames of"
      & Frame_Length'Image & " bytes");

   List.Add (":method", "POST");
   List.Add (":scheme", "http");
   List.Add (":path", "/upload");
   List.Add (":authority", "localhost");
   List.Add ("content-type", MIME.Application_Octet_Stream);

   HTTP2.Frame.Headers.Create
     (Enc_Table'Access, Settings'Access, 1, List,
      Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock.all);

   for K in 1 .. Frame_Count loop
      --  The whole frame payload, padding included, is accounted for the
      --  flow-control windows.

      while Integer'Min (Stream_Window, Connection_Window) < Frame_Length loop
         Process_Frame;
      end loop;

      Net.Buffered.Write
        (Sock.all,
         Stream_Element_Array'
           [0, 1, 0,                              --  length 256
            0,                                    --  type DATA
            (if K = Frame_Count then 9 else 8),   --  PADDED (+END_STREAM)
            0, 0, 0, 1,                           --  stream 1
            Padding,                              --  pad length
            Character'Pos ('x')]);                --  data
      Net.Buffered.Write
        (Sock.all, Stream_Element_Array'(1 .. Padding => 0));
      Net.Buffered.Flush (Sock.all);

      Stream_Window := Stream_Window - Frame_Length;
      Connection_Window := Connection_Window - Frame_Length;
   end loop;

   while not Done loop
      Process_Frame;
   end loop;

   Put_Line ("   response: " & To_String (Content));

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line
        ("   upload not completed: " & Exceptions.Exception_Name (E));
      AWS.Server.Shutdown (HTTP);
end H2_Padded_Data;
