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
--  Check that the authority of an HTTP/2 request, given by the :authority
--  pseudo header, is available as the Host header of the request (RFC 7540
--  8.1.2.3 and RFC 9113 8.3.1), for example for the virtual host
--  dispatcher. A request with a Host header different from :authority is
--  malformed.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Dispatchers.Callback;
with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;
with AWS.Services.Dispatchers.Virtual_Host;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;

procedure H2_Authority_Host is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;
   VH   : Services.Dispatchers.Virtual_Host.Handler;

   Sock     : Net.Socket_Access;
   Settings : HTTP2.Connection.Object;

   function CB (Request : AWS.Status.Data) return Response.Data;
   function CB_Local (Request : AWS.Status.Data) return Response.Data;

   procedure Open;
   procedure Close;

   procedure Send_Frame
     (Kind  : Stream_Element;
      Flags : Stream_Element;
      Id    : HTTP2.Stream_Id;
      Data  : Stream_Element_Array := [1 .. 0 => 0]);
   --  Send a frame

   procedure Wait (Id : HTTP2.Stream_Id);
   --  Read the frames until the answer on stream Id is complete, the stream
   --  is reset or the connection terminated, output the result. The windows
   --  are restored for the DATA frames received.

   --  The header block of a GET request: :method GET, :scheme http, :path
   --  (literal without indexing, indexed name), :authority localhost

   function Request
     (Path   : String;
      Method : Stream_Element := 16#82#) return Stream_Element_Array
   is
     (Stream_Element_Array'[Method, 16#86#, 16#04#,
                            Stream_Element (Path'Length)]
      & Stream_Element_Array'(for C of Path => Character'Pos (C)));
   --  A request without :authority

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build
        (MIME.Text_Plain, "default host=" & AWS.Status.Host (Request));
   end CB;

   --------------
   -- CB_Local --
   --------------

   function CB_Local (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build
        (MIME.Text_Plain, "localhost host=" & AWS.Status.Host (Request));
   end CB_Local;

   -----------
   -- Close --
   -----------

   procedure Close is
   begin
      Net.Shutdown (Sock.all);
      Net.Free (Sock);
   end Close;

   ----------
   -- Open --
   ----------

   procedure Open is
      New_Settings : HTTP2.Connection.Object;
   begin
      Settings := New_Settings;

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

   ----------
   -- Wait --
   ----------

   procedure Wait (Id : HTTP2.Stream_Id) is
      Received : Natural := 0;
      Content  : Unbounded_String;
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
                  Put_Line
                    ("   GOAWAY "
                     & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                  return;

               when K_RST_Stream =>
                  if Frame.Stream_Id = Id then
                     Put_Line
                       ("   RST_STREAM "
                        & HTTP2.Frame.RST_Stream.Object (Frame).Error'Image);
                     return;
                  end if;

               when K_Headers =>
                  if Frame.Stream_Id = Id
                    and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
                  then
                     Put_Line ("   answered without body");
                     return;
                  end if;

               when K_Data =>
                  declare
                     L : constant Natural := Natural (Frame.Length);
                  begin
                     if L > 0
                       and then not Frame.Has_Flag
                                      (HTTP2.Frame.End_Stream_Flag)
                     then
                        Send_Frame
                          (8, 0, 0,
                           [0, 0, Stream_Element (L / 256),
                            Stream_Element (L mod 256)]);
                        Send_Frame
                          (8, 0, Frame.Stream_Id,
                           [0, 0, Stream_Element (L / 256),
                            Stream_Element (L mod 256)]);
                     end if;

                     if Frame.Stream_Id = Id then
                        Received := Received + L;
                        Append
                          (Content,
                           HTTP2.Frame.Data.Object (Frame).Payload);

                        if Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
                           Put_Line ("   " & To_String (Content));
                           return;
                        end if;
                     end if;
                  end;

               when others =>
                  null;
            end case;
         end;
      end loop;

   exception
      when Net.Socket_Error =>
         Put_Line ("   connection closed");
   end Wait;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   function Header (Name, Value : String) return Stream_Element_Array is
     (Stream_Element_Array'[16#00#, Stream_Element (Name'Length)]
      & Stream_Element_Array'(for C of Name => Character'Pos (C))
      & Stream_Element_Array'[1 => Stream_Element (Value'Length)]
      & Stream_Element_Array'(for C of Value => Character'Pos (C)));
   --  A literal header field without indexing with a new name

   SID : HTTP2.Stream_Id := 1;

   None : constant Stream_Element_Array (1 .. 0) := [others => 0];
   --  No additional header

   procedure Check
     (Label  : String;
      Extra  : Stream_Element_Array;
      Path   : String := "/";
      Method : Stream_Element := 16#82#);
   --  Send a request with the Extra header block and output the result

   -----------
   -- Check --
   -----------

   procedure Check
     (Label  : String;
      Extra  : Stream_Element_Array;
      Path   : String := "/";
      Method : Stream_Element := 16#82#) is
   begin
      Put_Line (Label);
      Send_Frame (1, 5, SID, Request (Path, Method) & Extra);
      Wait (SID);
      SID := SID + 2;
   end Check;

begin
   Config.Set.Server_Name (CNF, "H2 authority host");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   Services.Dispatchers.Virtual_Host.Register
     (VH, "localhost", CB_Local'Unrestricted_Access);
   Services.Dispatchers.Virtual_Host.Register_Default_Callback
     (VH, AWS.Dispatchers.Callback.Create (CB'Unrestricted_Access));

   AWS.Server.Start (HTTP, VH, CNF);

   Open;

   Check (":authority only", Header (":authority", "localhost:8080"));
   Check
     (":authority and the same Host",
      Header (":authority", "LocalHost") & Header ("host", "localhost"));
   Check
     (":authority and another Host",
      Header (":authority", "localhost") & Header ("host", "other"));
   Check ("Host only", Header ("host", "localhost"));
   Check (":authority of another host", Header (":authority", "other"));

   Close;

   Put_Line ("AWS client");

   declare
      Connection : Client.HTTP_Connection;
      Result     : Response.Data;
   begin
      Client.Create
        (Connection,
         "http://localhost:" & Utils.Image (AWS.Server.Status.Port (HTTP)),
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => HTTPv2);
      Client.Get (Connection, Result, "/");
      --  The port is not output

      Put_Line
        ("   " & String'(Response.Message_Body (Result))
                   (1 .. String'("localhost host=localhost")'Length));
      Client.Close (Connection);
   end;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Authority_Host;
