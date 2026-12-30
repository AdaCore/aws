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

--  Test that a handshake done after Connect (Wait => False), by the first
--  Send or Receive or by Do_Handshake, checks the certificate of the server
--  and closes the connection on failure (RFC 9110, 4.3.4).
--
--  The certificate is for exact.test, *.wild.test, f*.part.test and *.top

with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Net.SSL;
with AWS.Net.Std;

procedure SSL_Deferred is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use AWS;

   type Operation is (Do_Send, Do_Receive, Do_Handshake);

   type Peer_Kind is (Secure, Plain);
   --  A plain peer does not answer with a TLS message

   procedure Check
     (Action : Operation;
      Host   : String;
      Peer   : Peer_Kind := Secure;
      Verify : Boolean   := True);
   --  Connect to the peer with this host name and make the handshake with the
   --  given action.

   Message : constant Stream_Element_Array (1 .. 10) := (others => 65);

   -----------
   -- Check --
   -----------

   procedure Check
     (Action : Operation;
      Host   : String;
      Peer   : Peer_Kind := Secure;
      Verify : Boolean   := True)
   is
      Listener : Net.Std.Socket_Type;
      Client   : Net.SSL.Socket_Type;
      Config   : Net.SSL.Config;
      Buffer   : Stream_Element_Array (1 .. 100);
      Last     : Stream_Element_Offset;

      task Server is
         entry Start;
         entry Result (Text : out Unbounded_String);
      end Server;

      ------------
      -- Server --
      ------------

      task body Server is

         procedure Read_All (Socket : Net.Socket_Type'Class);
         --  Read until the connection is closed by the client

         State : Unbounded_String;

         --------------
         -- Read_All --
         --------------

         procedure Read_All (Socket : Net.Socket_Type'Class) is
            Buffer : Stream_Element_Array (1 .. 1_000);
            Last   : Stream_Element_Offset;
         begin
            loop
               Socket.Receive (Buffer, Last);

               if Peer = Secure then
                  Append (State, "data received, ");
               end if;
            end loop;
         exception
            when E : Net.Socket_Error =>
               Append
                 (State,
                  (if Net.Is_Timeout (E) then "still open" else "closed"));
         end Read_All;

         Socket : Net.Std.Socket_Type;
         Config : Net.SSL.Config;

      begin
         accept Start;

         Net.Std.Accept_Socket (Listener, Socket);
         Socket.Set_Timeout (5.0);

         if Peer = Plain then
            Socket.Send (Message);
            Read_All (Socket);
            Socket.Shutdown;

         else
            Net.SSL.Initialize
              (Config,
               Security_Mode         => Net.SSL.TLS_Server,
               Server_Certificate    => "server.crt",
               Server_Key            => "server.key",
               Check_Certificate     => False,
               SSL_Handshake_Timeout => 5.0);

            declare
               SSL : Net.SSL.Socket_Type :=
                       Net.SSL.Secure_Server (Socket, Config);
            begin
               SSL.Set_Timeout (5.0);

               begin
                  if Action = Do_Receive then
                     SSL.Send (Message);
                  end if;
               exception
                  when Net.Socket_Error =>
                     --  The connection is closed, seen by Read_All
                     null;
               end;

               Read_All (SSL);
               SSL.Shutdown;
            end;
         end if;

         accept Result (Text : out Unbounded_String) do
            Text := State;
         end Result;

      exception
         when others =>
            accept Result (Text : out Unbounded_String) do
               Text := To_Unbounded_String ("unexpected exception");
            end Result;
      end Server;

      Success : Boolean := True;
      Closed  : Boolean;
      State   : Unbounded_String;

   begin
      Text_IO.Put
        (Action'Image & ' ' & Host & ' ' & Peer'Image
         & (if Verify then "" else " NO_CHECK") & ": ");

      Listener.Bind (0, "localhost");
      Listener.Listen;
      Server.Start;

      Net.SSL.Initialize
        (Config,
         Security_Mode         => Net.SSL.TLS_Client,
         Trusted_CA_Filename   => "ca.crt",
         Check_Certificate     => Verify,
         SSL_Handshake_Timeout => 5.0);

      Client.Set_Config (Config);
      Client.Set_Timeout (5.0);
      Client.Connect (Host, Listener.Get_Port, Wait => False);

      if not Client.Wait
               ((Net.Output => True, Net.Input => False)) (Net.Output)
      then
         Text_IO.Put ("not connected, ");
      end if;

      begin
         case Action is
            when Do_Send      => Net.Send (Client, Message);
            when Do_Receive   => Client.Receive (Buffer, Last);
            when Do_Handshake => Client.Do_Handshake;
         end case;
      exception
         when Net.Socket_Error =>
            Success := False;
      end;

      --  On failure the connection must be closed without a call to Shutdown

      Closed := Client.Get_FD = Net.No_Socket;

      if Success then
         Client.Shutdown;
      end if;

      Server.Result (State);

      Text_IO.Put_Line
        ((if Success then "accepted" else "refused")
         & (if Closed then ", closed" else ", open")
         & ", server: " & To_String (State));

      --  Shutdown is a no-op on a closed connection

      Client.Shutdown;
      Client.Free;
      Listener.Shutdown;
   end Check;

begin
   Net.Set_Host_Alias ("a.wild.test", "localhost");
   Net.Set_Host_Alias ("other.test", "localhost");

   for Action in Operation loop
      Check (Action, "a.wild.test");
      Check (Action, "other.test");
      Check (Action, "other.test", Verify => False);
      Check (Action, "a.wild.test", Peer => Plain);
   end loop;
end SSL_Deferred;
