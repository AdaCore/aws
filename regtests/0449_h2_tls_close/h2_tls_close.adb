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

--  Check that the last frames sent by the server on a secure HTTP/2
--  connection are received by a client still sending frames when the server
--  closes the connection (RFC 7540 6.8 and 9.1), and that the connection is
--  then cleanly closed.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Containers.String_Vectors;
with AWS.HTTP2;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Net.SSL;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;

procedure H2_TLS_Close is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   package SV renames AWS.Containers.String_Vectors;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   Ping : constant Stream_Element_Array :=
            [0, 0, 8, 6, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0];

   --  A GET request on stream 1: :method GET, :scheme https, :path / and
   --  :authority localhost.

   Get : constant Stream_Element_Array :=
           [0, 0, 14, 1, 5, 0, 0, 0, 1,
            16#82#, 16#87#, 16#84#, 16#01#, 9]
           & Stream_Element_Array'
               (for C of String'("localhost") => Character'Pos (C));

   --  A DATA frame on stream 0, this is a connection error (RFC 7540 6.1)

   Invalid : constant Stream_Element_Array :=
               [0, 0, 1, 0, 0, 0, 0, 0, 0, 16#61#];

   function CB (Request : AWS.Status.Data) return Response.Data;
   --  Answer without keep-alive to any request

   procedure Check (Label : String; Frame : Stream_Element_Array);
   --  Send Frame after which the server closes the connection, then some PING
   --  frames, and only then read what the server has sent.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      return R : Response.Data := Response.Build (MIME.Text_Plain, "bye") do
         Response.Set.Keep_Alive (R, False);
      end return;
   end CB;

   -----------
   -- Check --
   -----------

   procedure Check (Label : String; Frame : Stream_Element_Array) is
      SSL    : Net.SSL.Config;
      Client : Net.SSL.Socket_Type;
   begin
      Put_Line (Label);

      Net.SSL.Initialize
        (SSL,
         Security_Mode     => Net.SSL.TLS_Client,
         Check_Certificate => False,
         ALPN              => SV.To_Vector ("h2", 1));

      Client.Set_Config (SSL);
      Client.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Client.Set_Timeout (5.0);

      Net.Buffered.Write (Client, HTTP2.Client_Connection_Preface);
      Net.Buffered.Write
        (Client, Stream_Element_Array'[0, 0, 0, 4, 0, 0, 0, 0, 0]);
      Net.Buffered.Write (Client, Frame);
      Net.Buffered.Flush (Client);

      --  The delay is above the time the TLS layer is waiting for the client
      --  close_notify alert when closing the connection (0.25 seconds).

      for K in 1 .. 3 loop
         delay 0.35;
         Net.Buffered.Write (Client, Ping);
         Net.Buffered.Flush (Client);
      end loop;

      Put_Line ("   PING frames sent");

      loop
         declare
            Header : Stream_Element_Array (1 .. 9);
         begin
            Net.Buffered.Read (Client, Header);

            declare
               Payload : Stream_Element_Array
                           (1 .. Stream_Element_Offset (Header (2)) * 256
                                 + Stream_Element_Offset (Header (3)));
            begin
               if Payload'Length > 0 then
                  Net.Buffered.Read (Client, Payload);
               end if;

               case Header (4) is
                  when 0 =>
                     Put_Line ("   DATA, length" & Payload'Length'Image);
                  when 7 =>
                     Put_Line ("   GOAWAY, error" & Payload (8)'Image);
                  when others =>
                     null;
               end case;
            end;
         end;
      end loop;

   exception
      when E : Net.Socket_Error =>
         Put_Line
           ("   closed by the server: "
            & Boolean'Image
                (Exceptions.Exception_Message (E)
                 = "Receive : Socket closed by peer"));
         Net.Buffered.Shutdown (Client);
         Net.SSL.Release (SSL);
   end Check;

begin
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Security (CNF, True);
   Config.Set.Server_Certificate (CNF, "cert.pem");
   Config.Set.Server_Key (CNF, "");
   Config.Set.Exchange_Certificate (CNF, False);
   Config.Set.Check_Certificate (CNF, False);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Check ("answer without keep-alive", Get);
   Check ("connection error", Invalid);

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_TLS_Close;
