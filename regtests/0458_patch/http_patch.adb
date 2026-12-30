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

pragma Ada_2022;

--  Test the PATCH method (RFC 5789) on the server and on the client

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Messages;
with AWS.MIME;
with AWS.Net;
with AWS.Response;
with AWS.Server.Status;
with AWS.Services.Dispatchers.Method;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

procedure HTTP_Patch is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;

   Merge_Patch : constant String := "application/merge-patch+json";

   WS  : Server.HTTP;
   CNF : Config.Object;
   H   : Services.Dispatchers.Method.Handler;

   function Patch_CB (Request : Status.Data) return Response.Data;

   function Other_CB (Request : Status.Data) return Response.Data is
     (Response.Build
        (MIME.Text_Plain,
         "other " & Status.Request_Method'(Status.Method (Request))'Image));

   procedure Output (R : Response.Data);

   procedure Test (Version : HTTP_Protocol);
   --  Send some requests to the server

   procedure Test_Retry;
   --  Count the requests received by a server which is closing the connection
   --  without any answer.

   ------------
   -- Output --
   ------------

   procedure Output (R : Response.Data) is
   begin
      Put_Line
        (Messages.Image (Response.Status_Code (R))
         & ' ' & Response.Message_Body (R));
   end Output;

   --------------
   -- Patch_CB --
   --------------

   function Patch_CB (Request : Status.Data) return Response.Data is
      Method : constant Status.Request_Method := Status.Method (Request);
      Name   : constant String := Status.Method (Request);
   begin
      return Response.Build
        (MIME.Text_Plain,
         Method'Image & ' ' & Name & ' ' & Status.URI (Request)
         & " type=[" & Status.Content_Type (Request) & ']'
         & " length=" & Utils.Image (Status.Content_Length (Request))
         & " body=[" & To_String (Status.Binary_Data (Request)) & ']');
   end Patch_CB;

   ----------
   -- Test --
   ----------

   procedure Test (Version : HTTP_Protocol) is
      URL        : constant String := Server.Status.Local_URL (WS);
      Connection : Client.HTTP_Connection;
      Headers    : Client.Header_List;
      R          : Response.Data;
   begin
      Put_Line ("== " & Version'Image);

      Output
        (Client.Patch
           (URL & "/a", "{""a"":1}", Merge_Patch, HTTP_Version => Version));

      Output
        (Client.Patch
           (URL & "/b",
            Stream_Element_Array'(Translator.To_Stream_Element_Array ("bin")),
            HTTP_Version => Version));

      Client.Create (Connection, URL, HTTP_Version => Version);

      Client.Patch (Connection, R, "{}", Merge_Patch, "/c");
      Output (R);

      Client.Patch
        (Connection, R,
         Stream_Element_Array'(Translator.To_Stream_Element_Array ("bin")),
         MIME.Application_Octet_Stream, "/d");
      Output (R);

      Client.Patch (Connection, R, "", URI => "/empty");
      Output (R);

      --  The header given by the user is not duplicated

      Headers.Add (Messages.Content_Type_Token, "text/user");
      Client.Patch (Connection, R, "{}", Merge_Patch, "/e", Headers);
      Output (R);

      Client.Put (Connection, R, "put", "/f");
      Output (R);

      Client.Close (Connection);
   end Test;

   ----------------
   -- Test_Retry --
   ----------------

   procedure Test_Retry is

      Sock : Net.Socket_Type'Class := Net.Socket (False);

      protected Counter is
         procedure Increment;
         procedure Get_And_Reset (Value : out Natural);
      private
         Count : Natural := 0;
      end Counter;

      task Closing_Server;

      procedure Report (Label : String);

      -------------
      -- Counter --
      -------------

      protected body Counter is

         -------------------
         -- Get_And_Reset --
         -------------------

         procedure Get_And_Reset (Value : out Natural) is
         begin
            Value := Count;
            Count := 0;
         end Get_And_Reset;

         ---------------
         -- Increment --
         ---------------

         procedure Increment is
         begin
            Count := Count + 1;
         end Increment;

      end Counter;

      Ready : Boolean := False with Atomic;
      Stop  : Boolean := False with Atomic;

      --------------------
      -- Closing_Server --
      --------------------

      task body Closing_Server is
      begin
         Sock.Bind (0, "127.0.0.1", Family => Net.Family_Inet);
         Sock.Listen;
         Ready := True;

         loop
            declare
               Peer : Net.Socket_Type'Class := Net.Socket (False);
            begin
               Sock.Accept_Socket (Peer);
               exit when Stop;

               Peer.Set_Timeout (10.0);

               declare
                  Unused : constant Stream_Element_Array := Peer.Receive;
               begin
                  Counter.Increment;
               end;

               Peer.Shutdown;
            end;
         end loop;
      exception
         when E : others =>
            Put_Line ("server " & Exceptions.Exception_Information (E));
            Ready := True;
      end Closing_Server;

      ------------
      -- Report --
      ------------

      procedure Report (Label : String) is
         Count : Natural;
      begin
         Counter.Get_And_Reset (Count);
         Put_Line (Label & ':' & Count'Image & " request(s)");
      end Report;

      R : Response.Data;

   begin
      Put_Line ("== retry");

      while not Ready loop
         delay 0.01;
      end loop;

      declare
         URL : constant String :=
                 "http://127.0.0.1:" & Utils.Image (Sock.Get_Port);
         C1  : Client.HTTP_Connection;
         C2  : Client.HTTP_Connection;
      begin
         R := Client.Patch (URL, "x");
         Report ("patch");

         Client.Create (C1, URL);
         Client.Patch (C1, R, "x");
         Report ("patch, persistent");
         Client.Put (C1, R, "x");
         Report ("put, persistent");
         Client.Set_Retry (C1, 1);
         Client.Patch (C1, R, "x");
         Report ("patch, Set_Retry (1)");
         Client.Close (C1);

         Client.Create (C2, URL, Retry => 2);
         Client.Patch (C2, R, "x");
         Report ("patch, Create with Retry => 2");
         Client.Close (C2);
      end;

      --  Stop the server

      Stop := True;

      declare
         Peer : Net.Socket_Type'Class := Net.Socket (False);
      begin
         Peer.Connect ("127.0.0.1", Sock.Get_Port);
         Peer.Shutdown;
      end;
   end Test_Retry;

begin
   Services.Dispatchers.Method.Register
     (H, Status.PATCH, Patch_CB'Unrestricted_Access);
   Services.Dispatchers.Method.Register
     (H, Status.PUT, Other_CB'Unrestricted_Access);

   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (WS, H, CNF);

   Test (HTTPv1);
   Test (HTTPv2);

   Server.Shutdown (WS);

   Test_Retry;

exception
   when E : others =>
      Put_Line ("Main task " & Exceptions.Exception_Information (E));
      Server.Shutdown (WS);
end HTTP_Patch;
