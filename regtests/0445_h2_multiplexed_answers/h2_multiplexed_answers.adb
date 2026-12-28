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
--  Check that the Content-Length header of an HTTP/1.1 request is strictly

--  Check that the answers of HTTP/2 requests sent together on a connection
--  are all sent. The client only sends a frame when receiving one from the
--  server (SETTINGS acknowledgment and WINDOW_UPDATE frames), the server
--  must not wait for a frame from the client before sending the remaining
--  answers (RFC 7540 5.2 and 8.1). Some answers are larger than the
--  connection flow-control window and need WINDOW_UPDATE frames.

with Ada.Exceptions;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Frame.Window_Update;
with AWS.HTTP2.HPACK.Table;

procedure H2_Multiplexed_Answers is

   use Ada;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Byte_3;
   use type HTTP2.Stream_Id;
   use type HTTP2.Frame.Flags_Type;
   use all type HTTP2.Frame.Kind_Type;

   Big_Size : constant := 40_000;

   type Request is record
      Path     : access constant String;
      Received : Natural := 0;
      Ended    : Boolean := False;
   end record;

   Small : aliased constant String := "/small";
   Big   : aliased constant String := "/big";

   Requests : array (1 .. 5) of Request :=
                [(Small'Access, 0, False),
                 (Small'Access, 0, False),
                 (Big'Access, 0, False),
                 (Big'Access, 0, False),
                 (Small'Access, 0, False)];

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Sock      : Net.Socket_Access;
   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;

   function SID (K : Positive) return HTTP2.Stream_Id is
     (HTTP2.Stream_Id (2 * K - 1));
   --  Stream id of the K-th request

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      if AWS.Status.URI (Request) = Big then
         return Response.Build
           (MIME.Text_Plain, String'(1 .. Big_Size => 'x'));
      else
         return Response.Build (MIME.Text_Plain, "hello");
      end if;
   end CB;

   ----------
   -- Read --
   ----------

   procedure Read is

      function All_Ended return Boolean is
        (for all R of Requests => R.Ended);

   begin
      while not All_Ended loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
            Id    : constant HTTP2.Stream_Id := Frame.Stream_Id;
            K     : constant Natural :=
                      (if Id mod 2 = 1 and then Id <= SID (Requests'Last)
                       then Natural (Id + 1) / 2 else 0);
         begin
            case Frame.Kind is
               when K_Settings =>
                  if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                     HTTP2.Frame.Settings.Ack.Send (Sock.all);
                  end if;

               when K_GoAway =>
                  Put_Line
                    ("GOAWAY "
                     & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                  return;

               when K_RST_Stream =>
                  Put_Line
                    ("RST_STREAM on stream" & Id'Image & " "
                     & HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
                  return;

               when K_Headers | K_Data =>
                  if K /= 0 then
                     if Frame.Kind = K_Data then
                        Requests (K).Received :=
                          @ + Natural (Frame.Length);
                     end if;

                     if Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
                        Requests (K).Ended := True;

                     elsif Frame.Kind = K_Data and then Frame.Length > 0 then
                        --  Give back the window used by the frame

                        HTTP2.Frame.Window_Update.Create
                          (0, HTTP2.Frame.Window_Update.Size_Increment_Type
                                (Frame.Length)).Send (Sock.all);
                        HTTP2.Frame.Window_Update.Create
                          (Id, HTTP2.Frame.Window_Update.Size_Increment_Type
                                 (Frame.Length)).Send (Sock.all);
                     end if;
                  end if;

               when others =>
                  null;
            end case;
         end;
      end loop;

   exception
      when Net.Socket_Error =>
         Put_Line ("timeout");
   end Read;

begin
   Config.Set.Server_Name (CNF, "H2 multiplexed answers");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   --  Open a prior knowledge HTTP/2 connection and send all the requests
   --  before reading any frame from the server.

   Sock := Net.Socket (False);
   Sock.Connect
     (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
      AWS.Server.Status.Port (HTTP));
   Sock.Set_Timeout (5.0);

   Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
   HTTP2.Frame.Settings.Create
     (HTTP2.Frame.Settings.To_Set (CNF)).Send (Sock.all);

   for K in Requests'Range loop
      declare
         List : AWS.Headers.List;
      begin
         List.Add (":method", "GET");
         List.Add (":scheme", "http");
         List.Add (":path", Requests (K).Path.all);
         List.Add (":authority", "localhost");

         HTTP2.Frame.Headers.Create
           (Enc_Table'Access, Settings'Access, SID (K), List,
            Flags => HTTP2.Frame.End_Headers_Flag
                     or HTTP2.Frame.End_Stream_Flag).Send (Sock.all);
      end;
   end loop;

   Read;

   for K in Requests'Range loop
      Put_Line
        ("stream" & SID (K)'Image & " " & Requests (K).Path.all & ":"
         & Requests (K).Received'Image & " bytes"
         & (if Requests (K).Ended then "" else ", not ended"));
   end loop;

   Net.Shutdown (Sock.all);
   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Multiplexed_Answers;
