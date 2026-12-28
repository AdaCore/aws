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
--  Check that the HPACK decoder of the HTTP/2 server is robust against
--  integers and string lengths above any implementation limit (RFC 7541 5.1
--  and 5.2). Such a header block is a decoding error, the connection must be
--  terminated without affecting the server which must still answer the
--  requests on a new connection.
--
--  - a string literal with a length of 2_000_000_000 and no data, nothing
--    must be allocated from the length;
--  - an index encoded with a value above 2**32, it must not wrap around and
--    be taken as a valid index.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Settings;

procedure H2_HPACK_Limits is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;
   use all type HTTP2.Frame.Kind_Type;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   function CB (Request : AWS.Status.Data) return Response.Data;

   function Integer_Bytes
     (Value : Long_Long_Integer;
      N     : Positive;
      First : Stream_Element) return Stream_Element_Array;
   --  Encode Value with a prefix of N bits, First being the first byte bits
   --  above the prefix (RFC 7541 5.1).

   procedure Send_Request (Label : String; Block : Stream_Element_Array);
   --  Send a request with the given header block on a new connection and
   --  report how the server answers.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
   begin
      return Response.Build
        (MIME.Text_Plain, "hello " & AWS.Status.URI (Request));
   end CB;

   -------------------
   -- Integer_Bytes --
   -------------------

   function Integer_Bytes
     (Value : Long_Long_Integer;
      N     : Positive;
      First : Stream_Element) return Stream_Element_Array
   is
      Max : constant Long_Long_Integer := 2 ** N - 1;
      V   : Long_Long_Integer := Value;
   begin
      if V < Max then
         return [1 => First or Stream_Element (V)];
      end if;

      V := V - Max;

      declare
         Result : Stream_Element_Array (1 .. 12);
         Last   : Stream_Element_Offset := 1;
      begin
         Result (1) := First or Stream_Element (Max);

         while V >= 128 loop
            Last := Last + 1;
            Result (Last) := Stream_Element (V mod 128 + 128);
            V := V / 128;
         end loop;

         Last := Last + 1;
         Result (Last) := Stream_Element (V);

         return Result (1 .. Last);
      end;
   end Integer_Bytes;

   ------------------
   -- Send_Request --
   ------------------

   procedure Send_Request (Label : String; Block : Stream_Element_Array) is
      Sock     : Net.Socket_Access := Net.Socket (False);
      Settings : HTTP2.Connection.Object;
      Done     : Boolean := False;
   begin
      Put_Line (Label);

      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Sock.Set_Timeout (5.0);

      Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
      HTTP2.Frame.Settings.Create
        (HTTP2.Frame.Settings.Set'
           [1 => (HTTP2.Frame.Settings.INITIAL_WINDOW_SIZE, 65_535)])
        .Send (Sock.all);

      --  HEADERS frame with END_HEADERS and END_STREAM on stream 1

      Net.Buffered.Write
        (Sock.all,
         Stream_Element_Array'
           [0, 0, Stream_Element (Block'Length), 1, 5, 0, 0, 0, 1]);
      Net.Buffered.Write (Sock.all, Block);
      Net.Buffered.Flush (Sock.all);

      begin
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

                  when K_GoAway =>
                     Put_Line
                       ("   GOAWAY "
                        & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                     Done := True;

                  when K_Headers | K_Data =>
                     if Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
                        Put_Line ("   request answered");
                        Done := True;
                     end if;

                  when others =>
                     null;
               end case;
            end;
         end loop;

      exception
         when Net.Socket_Error =>
            Put_Line ("   connection closed");
      end;

      Net.Shutdown (Sock.all);
      Net.Free (Sock);
   end Send_Request;

   --  A valid request: :method GET, :scheme http, :path /

   Valid : constant Stream_Element_Array := [16#82#, 16#86#, 16#84#];

begin
   Config.Set.Server_Name (CNF, "H2 HPACK limits");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Send_Request ("valid request", Valid);

   --  Literal header field with incremental indexing and a new name "x",
   --  the value has a huge length but no data.

   Send_Request
     ("string literal with a length of 2_000_000_000",
      Valid & [16#40#, 16#01#, Character'Pos ('x')]
      & Integer_Bytes (2_000_000_000, 7, 0));

   Send_Request ("valid request after a huge string length", Valid);

   --  Indexed header field (RFC 7541 6.1) with an index of 2**32 + 2, which
   --  is 2 (:method GET) if the integer wraps around on 32 bits.

   Send_Request
     ("index above 2**32",
      Stream_Element_Array'[16#86#, 16#84#]
      & Integer_Bytes (2 ** 32 + 2, 7, 16#80#));

   Send_Request ("valid request after a huge index", Valid);

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_HPACK_Limits;
