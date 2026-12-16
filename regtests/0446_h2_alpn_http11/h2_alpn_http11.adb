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

--  Check the application protocol negotiated by a secure server with HTTP/2
--  activated. HTTP/1.1 is still served, it must be selected for a client
--  not supporting HTTP/2 and h2 must be preferred by the server for a client
--  supporting both (RFC 7540 3.3, RFC 7301 3.2).

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.Containers.String_Vectors;
with AWS.HTTP2;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Net.SSL;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

procedure H2_ALPN_HTTP11 is

   use Ada;
   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   package SV renames AWS.Containers.String_Vectors;

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   function CB (Request : AWS.Status.Data) return Response.Data;
   --  Answer "hello" to any request

   procedure Check (Label : String; Protocols : SV.Vector);
   --  Connect to the server with the given ALPN protocols, output the
   --  negotiated protocol and check that the server talks this protocol.

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      pragma Unreferenced (Request);
   begin
      return Response.Build (MIME.Text_Plain, "hello");
   end CB;

   -----------
   -- Check --
   -----------

   procedure Check (Label : String; Protocols : SV.Vector) is
      SSL    : Net.SSL.Config;
      Client : Net.SSL.Socket_Type;
   begin
      Net.SSL.Initialize
        (SSL,
         Security_Mode     => Net.SSL.TLS_Client,
         Check_Certificate => False,
         ALPN              => Protocols);

      Client.Set_Config (SSL);
      Client.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Client.Set_Timeout (5.0);

      declare
         Protocol : constant String := Client.ALPN_Get;
      begin
         Put_Line (Label & ": protocol """ & Protocol & '"');

         if Protocol = "h2" then
            --  The client connection preface is followed by a SETTINGS
            --  frame, here empty. The server must answer with its own
            --  SETTINGS frame as first frame (RFC 7540 3.5).

            Net.Buffered.Write (Client, HTTP2.Client_Connection_Preface);
            Net.Buffered.Write
              (Client, Stream_Element_Array'[0, 0, 0, 4, 0, 0, 0, 0, 0]);
            Net.Buffered.Flush (Client);

            declare
               Header : Stream_Element_Array (1 .. 9);
            begin
               Net.Buffered.Read (Client, Header);
               Put_Line
                 ("   HTTP/2 SETTINGS frame received: "
                  & Boolean'Image (Header (4) = 4));
            end;

            --  Close the connection cleanly, acknowledge the server
            --  settings and send a GOAWAY frame with the NO_ERROR code.

            Net.Buffered.Write
              (Client,
               Stream_Element_Array'
                 [0, 0, 0, 4, 1, 0, 0, 0, 0,
                  0, 0, 8, 7, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
            Net.Buffered.Flush (Client);

         else
            Net.Buffered.Put_Line (Client, "GET /hello HTTP/1.1");
            Net.Buffered.Put_Line (Client, "Host: localhost");
            Net.Buffered.Put_Line (Client, "Connection: close");
            Net.Buffered.New_Line (Client);
            Net.Buffered.Flush (Client);

            Put_Line ("   " & Net.Buffered.Get_Line (Client));
         end if;
      end;

      Net.Buffered.Shutdown (Client);
      Net.SSL.Release (SSL);

   exception
      when E : others =>
         Put_Line (Label & ": " & Exceptions.Exception_Message (E));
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

   Check ("client without ALPN", SV.Empty_Vector);
   Check ("client http/1.1", SV.To_Vector ("http/1.1", 1));
   Check ("client h2, http/1.1", SV."&" ("h2", "http/1.1"));
   Check ("client http/1.1, h2", SV."&" ("http/1.1", "h2"));

   AWS.Server.Shutdown (HTTP);
end H2_ALPN_HTTP11;
