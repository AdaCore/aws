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

--  The session cookies may be received in separate Cookie header fields:
--  HTTP/2 allows splitting the cookie-pairs into separate fields
--  (RFC 7540 8.1.2.5, RFC 9113 8.2.3) and browsers do so. The session
--  must be kept whatever the header field holding each session cookie.

with Ada.Strings.Unbounded;
with Ada.Text_IO;

with GNAT.SHA256;

with AWS.Client;
with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Session;
with AWS.Status;

procedure Split_Cookies is

   use Ada;
   use Ada.Strings.Unbounded;
   use GNAT;

   use AWS;

   type Fields is array (Positive range <>) of Unbounded_String;
   --  The Cookie header fields of a request

   function CB (Request : Status.Data) return Response.Data;

   procedure Call (Label : String; Cookies : Fields; H2 : Boolean);
   --  Send a request with the given Cookie header fields and display the
   --  counter value and whether the original session is used.

   Host : constant String := "127.0.0.1";
   Key  : constant String := "counter";

   WS  : Server.HTTP;
   CNF : Config.Object;

   SID   : Session.Id := Session.No_Session;
   P_SID : String (1 .. SHA256.Message_Digest'Length);
   --  The first session created

   Last_SID : Session.Id := Session.No_Session;
   --  The session of the last request

   ----------
   -- Call --
   ----------

   procedure Call (Label : String; Cookies : Fields; H2 : Boolean) is
      use type Session.Id;

      Headers : Client.Header_List;
   begin
      for C of Cookies loop
         Headers.Add ("Cookie", To_String (C));
      end loop;

      declare
         Answer : constant String :=
                    Response.Message_Body
                      (Client.Get
                         (Server.Status.Local_URL (WS),
                          Headers      => Headers,
                          HTTP_Version =>
                            (if H2 then HTTPv2 else HTTPv1)));
      begin
         Text_IO.Put_Line
           (Label & ": " & Answer
            & ", same session " & Boolean'Image (Last_SID = SID));
      end;
   end Call;

   --------
   -- CB --
   --------

   function CB (Request : Status.Data) return Response.Data is
      use type Session.Id;

      Current : constant Session.Id := Status.Session (Request);
      N       : Natural := 0;
   begin
      if SID = Session.No_Session then
         SID := Current;
         P_SID := Status.Session_Private (Request);
      end if;

      Last_SID := Current;

      if Session.Exist (Current, Key) then
         N := Session.Get (Current, Key) + 1;
      end if;

      Session.Set (Current, Key, N);

      return Response.Build (MIME.Text_Plain, "N =" & Natural'Image (N));
   end CB;

begin
   Config.Set.Server_Name (CNF, "split_cookies");
   Config.Set.Server_Host (CNF, Host);
   Config.Set.Server_Port (CNF, 0);
   Config.Set.Session (CNF, True);
   Config.Set.HTTP2_Activated (CNF, True);

   Server.Start (WS, CB'Unrestricted_Access, CNF);

   --  First request, create the session

   Call ("No cookie", [1 .. 0 => <>], H2 => False);

   declare
      SID_Cookie   : constant Unbounded_String :=
                       To_Unbounded_String
                         (Config.Session_Name (CNF) & '='
                          & Session.Image (SID));
      P_SID_Cookie : constant Unbounded_String :=
                       To_Unbounded_String
                         (Config.Session_Private_Name (CNF) & '=' & P_SID);

      One_Field : constant Fields := [SID_Cookie & "; " & P_SID_Cookie];
      SID_First : constant Fields := [SID_Cookie, P_SID_Cookie];
      P_First   : constant Fields := [P_SID_Cookie, SID_Cookie];
   begin
      Call ("HTTP/1 one field", One_Field, H2 => False);
      Call ("HTTP/1 session id first", SID_First, H2 => False);
      Call ("HTTP/1 private first", P_First, H2 => False);

      Call ("HTTP/2 one field", One_Field, H2 => True);
      Call ("HTTP/2 session id first", SID_First, H2 => True);
      Call ("HTTP/2 private first", P_First, H2 => True);
   end;

   Server.Shutdown (WS);
end Split_Cookies;
