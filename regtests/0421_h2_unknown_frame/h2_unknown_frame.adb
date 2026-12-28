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
--  Check that the frames of an unknown type are ignored and discarded by
--  the HTTP/2 server and client (RFC 7540 4.1 and 5.5). The payload of such
--  frames must be skipped, no answer must be sent for them and the frames
--  received next must be properly read.
--
--  The server is tested with a raw client sending unknown frames on the
--  connection and on a stream, then a PING and a request. The client is
--  tested with a minimal raw server sending unknown frames before the
--  answer.

with Ada.Exceptions;
with Ada.Streams;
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
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Ping;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Unknown_Frame is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Frame.Flags_Type;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   procedure Send_Unknown
     (Sock      : Net.Socket_Type'Class;
      Kind      : Stream_Element;
      Stream_Id : Stream_Element;
      Payload   : String);
   --  Send a frame of type Kind with the given payload

   procedure Test_Server;
   --  Unknown frames sent to the server

   procedure Test_Client;
   --  Unknown frames sent to the client

   ------------------
   -- Send_Unknown --
   ------------------

   procedure Send_Unknown
     (Sock      : Net.Socket_Type'Class;
      Kind      : Stream_Element;
      Stream_Id : Stream_Element;
      Payload   : String) is
   begin
      Net.Buffered.Write
        (Sock,
         Stream_Element_Array'
           [0, 0, Stream_Element (Payload'Length),   --  length
            Kind,                                    --  type
            0,                                       --  flags
            0, 0, 0, Stream_Id]);                    --  stream id

      for C of Payload loop
         Net.Buffered.Write
           (Sock, Stream_Element_Array'[1 => Character'Pos (C)]);
      end loop;

      Net.Buffered.Flush (Sock);
   end Send_Unknown;

   -----------------
   -- Test_Client --
   -----------------

   procedure Test_Client is

      Listener : Net.Socket_Type'Class := Net.Socket (False);

      task Server is
         entry Start;
      end Server;

      task body Server is
         Sock      : Net.Socket_Type'Class := Net.Socket (False);
         Settings  : aliased HTTP2.Connection.Object;
         Enc_Table : aliased HTTP2.HPACK.Table.Object;
         Preface   : Stream_Element_Array
                       (HTTP2.Client_Connection_Preface'Range);
         SID       : HTTP2.Stream_Id := 0;
         List      : AWS.Headers.List;
      begin
         accept Start;

         Listener.Accept_Socket (Sock);
         Sock.Set_Timeout (5.0);

         Net.Buffered.Read (Sock, Preface);

         HTTP2.Frame.Settings.Create
           (HTTP2.Frame.Settings.Set'
              [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
           .Send (Sock);

         --  An unknown frame on the connection

         Send_Unknown (Sock, 16#16#, 0, "UNKNOWN!");

         --  Read the request

         while SID = 0 loop
            declare
               Frame : constant HTTP2.Frame.Object'Class :=
                         HTTP2.Frame.Read (Sock, Settings);
            begin
               if Frame.Stream_Id /= 0
                 and then Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag)
               then
                  SID := Frame.Stream_Id;
               end if;
            end;
         end loop;

         --  An unknown frame on the request stream, then the answer

         Send_Unknown (Sock, 16#20#, Stream_Element (SID), "xyz");

         List.Add (":status", "200");
         List.Add ("content-length", "2");

         HTTP2.Frame.Headers.Create
           (Enc_Table'Access, Settings'Access, SID, List,
            Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock);

         HTTP2.Frame.Data.Create (SID, "ok").Send (Sock);

         --  Wait for the client to close the connection

         begin
            loop
               declare
                  Frame : constant HTTP2.Frame.Object'Class :=
                            HTTP2.Frame.Read (Sock, Settings)
                    with Unreferenced;
               begin
                  null;
               end;
            end loop;
         exception
            when Net.Socket_Error =>
               Net.Shutdown (Sock);
         end;

      exception
         when E : others =>
            Put_Line ("server error: " & Exceptions.Exception_Message (E));
      end Server;

      Connection : Client.HTTP_Connection;
      Result     : Response.Data;

   begin
      Put_Line ("client receiving unknown frames");

      Listener.Bind (0, "127.0.0.1");
      Listener.Listen;

      Server.Start;

      Client.Create
        (Connection,
         "http://127.0.0.1:" & Utils.Image (Listener.Get_Port),
         Timeouts     => Client.Timeouts (Each => 5.0),
         HTTP_Version => HTTPv2);

      Client.Get (Connection, Result, URI => "/");

      Put_Line
        ("   status=" & Messages.Image (Response.Status_Code (Result))
         & " body=""" & Response.Message_Body (Result) & '"');

      Client.Close (Connection);
      Net.Shutdown (Listener);

   exception
      when E : others =>
         Put_Line ("client error: " & Exceptions.Exception_Message (E));
         Client.Close (Connection);
         Net.Shutdown (Listener);
   end Test_Client;

   -----------------
   -- Test_Server --
   -----------------

   procedure Test_Server is

      function CB (Request : AWS.Status.Data) return Response.Data;

      --------
      -- CB --
      --------

      function CB (Request : AWS.Status.Data) return Response.Data is
      begin
         return Response.Build
           (MIME.Text_Plain, "hello " & AWS.Status.URI (Request));
      end CB;

      HTTP      : AWS.Server.HTTP;
      CNF       : Config.Object := Config.Get_Current;
      Sock      : Net.Socket_Access;
      Settings  : aliased HTTP2.Connection.Object;
      Enc_Table : aliased HTTP2.HPACK.Table.Object;
      List      : AWS.Headers.List;
      Content   : Unbounded_String;
      Pings     : Natural := 0;
      Done      : Boolean := False;

   begin
      Put_Line ("server receiving unknown frames");

      Config.Set.Server_Name (CNF, "H2 unknown frame");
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
           [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
        .Send (Sock.all);

      --  Unknown frames on the connection, the second one uses the ALTSVC
      --  type (RFC 7838) which is not supported. Then on the stream used
      --  below before it is opened.

      Send_Unknown (Sock.all, 16#16#, 0, "UNKNOWN!");
      Send_Unknown (Sock.all, 16#0A#, 0, "altsvc");
      Send_Unknown (Sock.all, 16#FE#, 1, "x");
      Send_Unknown (Sock.all, 16#16#, 0, "");

      --  A PING which must be the only one acknowledged

      HTTP2.Frame.Ping.Create
        (HTTP2.Frame.Ping.Opaque_Data'[others => 16#41#]).Send (Sock.all);

      List.Add (":method", "GET");
      List.Add (":scheme", "http");
      List.Add (":path", "/request");
      List.Add (":authority", "localhost");

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, 1, List,
         Flags => HTTP2.Frame.End_Headers_Flag
                  or HTTP2.Frame.End_Stream_Flag).Send (Sock.all);

      while not Done loop
         declare
            Frame : constant HTTP2.Frame.Object'Class :=
                      HTTP2.Frame.Read (Sock.all, Settings);
         begin
            case Frame.Kind is
               when K_Settings =>
                  if not Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                     HTTP2.Frame.Settings.Ack.Send (Sock.all);
                  end if;

               when K_Ping =>
                  if Frame.Has_Flag (HTTP2.Frame.Ack_Flag) then
                     Pings := Pings + 1;
                  end if;

               when K_GoAway =>
                  declare
                     G : constant HTTP2.Frame.GoAway.Object :=
                           HTTP2.Frame.GoAway.Object (Frame);
                  begin
                     Put_Line
                       ("   GOAWAY received " & G.Error'Image
                        & (if G.Has_Data then " " & G.Data else ""));
                  end;

                  Done := True;

               when K_Headers =>
                  Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

               when K_Data =>
                  Append (Content, HTTP2.Frame.Data.Object (Frame).Payload);
                  Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);

               when others =>
                  null;
            end case;
         end;
      end loop;

      Put_Line ("   PING acknowledged:" & Pings'Image);
      Put_Line ("   response: " & To_String (Content));

      Net.Shutdown (Sock.all);
      AWS.Server.Shutdown (HTTP);

   exception
      when E : others =>
         Put_Line ("   server test error: " & Exceptions.Exception_Name (E));
         AWS.Server.Shutdown (HTTP);
   end Test_Server;

begin
   Test_Server;
   Test_Client;
end H2_Unknown_Frame;
