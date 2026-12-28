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
--  Check that a header with an empty value is properly encoded by the HPACK
--  encoder (RFC 7541 6.2), the value literal must be sent even if empty. The
--  same header list is encoded twice, the second time the header name is
--  found in the dynamic table. Each header block is decoded.

with Ada.Exceptions;
with Ada.Streams;
with Ada.Text_IO;

with AWS.Headers;
with AWS.HTTP2.Connection;
with AWS.HTTP2.HPACK.Table;

procedure H2_Empty_Header_Value is

   use Ada.Streams;
   use Ada.Text_IO;
   use AWS;

   Settings  : aliased HTTP2.Connection.Object;
   Enc_Table : aliased HTTP2.HPACK.Table.Object;
   Dec_Table : aliased HTTP2.HPACK.Table.Object;
   List      : AWS.Headers.List;

begin
   List.Add ("x-empty", "");
   List.Add ("x-other", "value");

   for K in 1 .. 2 loop
      declare
         Block : constant Stream_Element_Array :=
                   HTTP2.HPACK.Encode
                     (Enc_Table'Access, Settings'Access, List);
         I     : Stream_Element_Offset := Block'First;

         function End_Of_Stream return Boolean is (I > Block'Last);

         function Get_Byte return Stream_Element;

         --------------
         -- Get_Byte --
         --------------

         function Get_Byte return Stream_Element is
         begin
            I := I + 1;
            return Block (I - 1);
         end Get_Byte;

         function Decode is new HTTP2.HPACK.Decode (End_Of_Stream, Get_Byte);

         H : constant AWS.Headers.List :=
               Decode (Dec_Table'Access, Settings'Access);
      begin
         Put_Line ("header block" & K'Image);

         for J in 1 .. H.Count loop
            Put_Line
              ("   " & String'(H.Get_Name (J))
               & "=""" & String'(H.Get_Value (J)) & '"');
         end loop;
      end;
   end loop;

exception
   when E : others =>
      Put_Line ("   error: " & Ada.Exceptions.Exception_Message (E));
end H2_Empty_Header_Value;
