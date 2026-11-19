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

--  Check HTTP/2 requests and responses with header blocks larger than the
--  maximum frame size. The header block must be split into a HEADERS frame
--  and CONTINUATION frames, each at most of the maximum frame size (RFC 7540
--  4.2 and 6.10). One header is larger than the maximum frame size so it is
--  split over two frames.

with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with AWS.Client;
with AWS.Config.Set;
with AWS.Headers;
with AWS.MIME;
with AWS.Response.Set;
with AWS.Server.Status;
with AWS.Status;
with AWS.Utils;

procedure H2_Large_Headers is

   use Ada;
   use Ada.Text_IO;
   use AWS;

   Big_Count  : constant := 4;
   Big_Size   : constant := 6_000;
   Huge_Size  : constant := 20_000;
   --  More than the maximum frame size (16_384)

   HTTP : AWS.Server.HTTP;
   CNF  : Config.Object := Config.Get_Current;

   function Name (Prefix : String; K : Positive) return String is
     (Prefix & Strings.Fixed.Trim (K'Image, Strings.Left));

   function Value (Size : Positive) return String is
     (Strings.Fixed."*" (Size, 'v'));

   procedure Add (Headers : in out AWS.Headers.List; Prefix : String);
   --  Add the large headers into Headers

   function Check
     (Headers : AWS.Headers.List; Prefix : String) return String;
   --  Returns a summary of the large headers found in Headers

   ---------
   -- Add --
   ---------

   procedure Add (Headers : in out AWS.Headers.List; Prefix : String) is
   begin
      for K in 1 .. Big_Count loop
         Headers.Add (Name (Prefix, K), Value (Big_Size));
      end loop;

      Headers.Add (Prefix & "huge", Value (Huge_Size));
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
         if Headers.Get (Name (Prefix, K)) = Value (Big_Size) then
            Found := Found + 1;
         end if;
      end loop;

      return "big=" & Utils.Image (Found)
        & " huge="
        & Boolean'Image (Headers.Get (Prefix & "huge") = Value (Huge_Size));
   end Check;

   --------
   -- CB --
   --------

   function CB (Request : AWS.Status.Data) return Response.Data is
      R       : Response.Data;
      Headers : AWS.Headers.List;
   begin
      Put_Line
        ("   callback " & AWS.Status.Method (Request) & " "
         & Check (AWS.Status.Header (Request), "x-req-")
         & " body length="
         & Utils.Image (Natural (AWS.Status.Binary_Size (Request))));

      R := Response.Build (MIME.Text_Plain, "ok");

      Add (Headers, "x-resp-");

      for K in 1 .. Headers.Count loop
         Response.Set.Add_Header (R, Headers.Get_Name (K), Headers.Get_Value (K));
      end loop;

      return R;
   end CB;

   ----------
   -- Send --
   ----------

   procedure Send (Label : String; Data : String) is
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

      if Data = "" then
         AWS.Client.Get (Connection, R, Headers => Headers);
      else
         AWS.Client.Post
           (Connection, R, Data,
            Content_Type => MIME.Text_Plain,
            Headers      => Headers);
      end if;

      Put_Line
        ("   status=" & Response.Status_Code (R)'Image
         & " body=""" & Response.Message_Body (R) & """ "
         & Check (Response.Header (R), "x-resp-"));

      AWS.Client.Close (Connection);
   end Send;

begin
   Config.Set.Server_Name (CNF, "H2 large headers");
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);
   Config.Set.HTTP2_Activated (CNF, True);

   AWS.Server.Start (HTTP, CB'Unrestricted_Access, CNF);

   Send ("POST, large headers, with body", "hello");
   Send ("GET, large headers, no body", "");

   AWS.Server.Shutdown (HTTP);

exception
   when E : others =>
      Put_Line ("Error: " & Exceptions.Exception_Information (E));
      AWS.Server.Shutdown (HTTP);
end H2_Large_Headers;
