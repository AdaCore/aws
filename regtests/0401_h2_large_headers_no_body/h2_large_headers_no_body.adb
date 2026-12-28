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

--  Check HTTP/2 messages without content whose header block is larger than
--  the maximum frame size. The END_STREAM flag is set on the HEADERS frame
--  and takes effect at the end of the header block, after the CONTINUATION
--  frames (RFC 7540 5.1 and 6.2):
--
--  - responses without body (204 and HEAD) and with an empty body;
--  - requests without body.
--
--  Also check that a request ending with an empty DATA frame is accepted.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;
with AWS.Translator;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.HPACK.Table;

procedure H2_Large_Headers_No_Body is

   use Ada;
   use Ada.Streams;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use type HTTP2.Stream_Id;
   use all type HTTP2.Frame.Kind_Type;

   Big_Count : constant := 4;
   Big_Size  : constant := 6_000;
   --  Four headers of 6_000 bytes, more than the maximum frame size

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   function Name (Prefix : String; K : Positive) return String is
     (Prefix & Strings.Fixed.Trim (K'Image, Strings.Left));

   Big_Value : constant String := Strings.Fixed."*" (Big_Size, 'v');

   procedure Add (Headers : in out AWS.Headers.List; Prefix : String);
   --  Add the large headers into Headers

   function Check
     (Headers : AWS.Headers.List; Prefix : String) return String;
   --  Returns the number of large headers found in Headers

   ---------
   -- Add --
   ---------

   procedure Add (Headers : in out AWS.Headers.List; Prefix : String) is
   begin
      for K in 1 .. Big_Count loop
         Headers.Add (Name (Prefix, K), Big_Value);
      end loop;
   end Add;

   -----------
   -- Check --
   -----------

   function Check
     (Headers : AWS.Headers.List; Prefix : String) return String
   is
      Found : Natural := 0;
   begin
      for K in 1 .. Big_Count loop
         if Headers.Get (Name (Prefix, K)) = Big_Value then
            Found := Found + 1;
         end if;
      end loop;

      return "big=" & Utils.Image (Found);
   end Check;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      URI     : constant String := AWS.Status.URI (Request);
      R       : Response.Data;
      Headers : AWS.Headers.List;
   begin
      Put_Line
        ("   callback " & AWS.Status.Method (Request) & " " & URI & " "
         & Check (AWS.Status.Header (Request), "x-req-")
         & " body=""" & To_String (AWS.Status.Binary_Data (Request)) & '"');

      if URI = "/no-content" then
         R := Response.Acknowledge (Messages.S204);
      else
         R := Response.Build (MIME.Text_Plain, "");
      end if;

      Add (Headers, "x-resp-");

      for K in 1 .. Headers.Count loop
         Response.Set.Add_Header
           (R, Headers.Get_Name (K), Headers.Get_Value (K));
      end loop;

      return R;
   end CB;

   ----------
   -- Send --
   ----------

   procedure Send (Label : String; Method : String; URI : String) is
      Connection : AWS.Client.HTTP_Connection;
      Headers    : AWS.Client.Header_List;
      List       : AWS.Headers.List;
      R          : Response.Data;
   begin
      Put_Line (Label);

      Add (List, "x-req-");

      for K in 1 .. List.Count loop
         Headers.Add (List.Get_Name (K), List.Get_Value (K));
      end loop;

      AWS.Client.Create
        (Connection, AWS.Server.Status.Local_URL (HTTP),
         Timeouts     => AWS.Client.Timeouts (Each => 10.0),
         HTTP_Version => HTTPv2);

      if Method = "HEAD" then
         AWS.Client.Head (Connection, R, URI => URI, Headers => Headers);
      else
         AWS.Client.Get (Connection, R, URI => URI, Headers => Headers);
      end if;

      Put_Line
        ("   status=" & Response.Status_Code (R)'Image
         & " body=""" & Response.Message_Body (R) & """ "
         & Check (Response.Header (R), "x-resp-"));

      AWS.Client.Close (Connection);
   end Send;

   -------------------------
   -- Raw_Empty_Data_Last --
   -------------------------

   procedure Raw_Empty_Data_Last is
      Sock      : constant Net.Socket_Access := Net.Socket (False);
      Settings  : aliased HTTP2.Connection.Object;
      Enc_Table : aliased HTTP2.HPACK.Table.Object;
      List      : AWS.Headers.List;
      Status    : Unbounded_String;
      Done      : Boolean := False;
   begin
      Put_Line ("raw POST ending with an empty DATA frame");

      Sock.Connect
        (Net.Localhost (AWS.Server.Status.Is_IPv6 (HTTP)),
         AWS.Server.Status.Port (HTTP));
      Sock.Set_Timeout (10.0);

      Net.Buffered.Write (Sock.all, HTTP2.Client_Connection_Preface);
      HTTP2.Frame.Settings.Create
        (HTTP2.Frame.Settings.To_Set (CNF)).Send (Sock.all);

      List.Add (":method", "POST");
      List.Add (":scheme", "http");
      List.Add (":path", "/empty-data");
      List.Add (":authority", "localhost");
      List.Add ("content-type", MIME.Text_Plain);

      HTTP2.Frame.Headers.Create
        (Enc_Table'Access, Settings'Access, 1, List,
         Flags => HTTP2.Frame.End_Headers_Flag).Send (Sock.all);

      HTTP2.Frame.Data.Create
        (1,
         new Stream_Element_Array'(Translator.To_Stream_Element_Array ("hi")),
         End_Stream => False).Send (Sock.all);

      HTTP2.Frame.Data.Create
        (1, new Stream_Element_Array'(1 .. 0 => 0),
         End_Stream => True).Send (Sock.all);

      --  Read the answer, only the frames kind are checked as the response
      --  headers are not decoded.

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

               when K_Headers =>
                  if Frame.Stream_Id = 1 then
                     Append (Status, "HEADERS ");
                     Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
                  end if;

               when K_Continuation =>
                  if Frame.Stream_Id = 1 then
                     Append (Status, "CONTINUATION ");
                  end if;

               when K_Data =>
                  if Frame.Stream_Id = 1 then
                     Append (Status, "DATA ");
                     Done := Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag);
                  end if;

               when K_GoAway =>
                  Append
                    (Status,
                     "GOAWAY "
                     & HTTP2.Frame.GoAway.Object (Frame).Error'Image);
                  Done := True;

               when others =>
                  null;
            end case;
         end;
      end loop;

      Put_Line ("   frames received: " & To_String (Status));

      Net.Shutdown (Sock.all);
   end Raw_Empty_Data_Last;

begin
   Config.Set.Server_Name (CNF, "H2 large headers no body");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Send ("GET, response 204 without body", "GET", "/no-content");
   Send ("HEAD, response without body", "HEAD", "/empty");
   Send ("GET, response with an empty body", "GET", "/empty");

   Raw_Empty_Data_Last;

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Large_Headers_No_Body;
