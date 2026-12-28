------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                       Copyright (C) 2026, AdaCore                        --
--                                                                          --
--  This library is free software;  you can redistribute it and/or modify   --
--  it under terms of the  GNU General Public License  as published by the  --
--  Free Software  Foundation;  either version 3,  or (at your  option) any --
--  later version. This library is distributed in the hope that it will be  --
--  useful, but WITHOUT ANY WARRANTY;  without even the implied warranty of --
--  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.                    --
--                                                                          --
--  As a special exception under Section 7 of GPL version 3, you are        --
--  granted additional permissions described in the GCC Runtime Library     --
--  Exception, version 3.1, as published by the Free Software Foundation.   --
--                                                                          --
--  You should have received a copy of the GNU General Public License and   --
--  a copy of the GCC Runtime Library Exception along with this program;    --
--  see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see   --
--  <http://www.gnu.org/licenses/>.                                         --
--                                                                          --
--  As a special exception, if other files instantiate generics from this   --
--  unit, or you link this unit with other files to produce an executable,  --
--  this  unit  does not  by itself cause  the resulting executable to be   --
--  covered by the GNU General Public License. This exception does not      --
--  however invalidate any other reasons why the executable file  might be  --
--  covered by the  GNU Public License.                                     --
------------------------------------------------------------------------------

package body AWS.Resources.Streams.Ranges is

   CRLF : constant String := [ASCII.CR, ASCII.LF];

   function Length (S : Segment) return Stream_Element_Offset is
     (if S.Text_Length > 0
      then Stream_Element_Offset (S.Text_Length)
      else S.Last - S.First + 1);
   --  Number of bytes of a segment

   -----------
   -- Close --
   -----------

   overriding procedure Close (Resource : in out Stream_Type) is
   begin
      if Resource.Close_Source then
         Close (Resource.Source);
      else
         Resource.Source := null;
      end if;

      Resource.Segments.Clear;
   end Close;

   -----------------
   -- End_Of_File --
   -----------------

   overriding function End_Of_File (Resource : Stream_Type) return Boolean is
   begin
      return Resource.Index > Resource.Size;
   end End_Of_File;

   ----------
   -- Open --
   ----------

   procedure Open
     (Resource     : in out Stream_Type;
      Source       : File_Type;
      Size         : Stream_Element_Offset;
      Ranges       : Byte_Range_Array;
      Content_Type : String;
      Close_Source : Boolean)
   is
      function Image (V : Stream_Element_Offset) return String;
      --  Image of V without leading space

      procedure Append (Item : Segment);
      --  Append a segment to the content

      ------------
      -- Append --
      ------------

      procedure Append (Item : Segment) is
      begin
         Resource.Segments.Append (Item);
         Resource.Size := Resource.Size + Length (Item);
      end Append;

      -----------
      -- Image --
      -----------

      function Image (V : Stream_Element_Offset) return String is
         I : constant String := V'Image;
      begin
         return I (I'First + 1 .. I'Last);
      end Image;

   begin
      Resource.Source       := Source;
      Resource.Close_Source := Close_Source;
      Resource.Segments.Clear;
      Resource.Size         := 0;

      if Ranges'Length = 1 then
         Append
           ((Text_Length => 0, Text => "",
             First => Ranges (Ranges'First).First,
             Last  => Ranges (Ranges'First).Last));

      else
         --  Each body part has a Content-Type and Content-Range header, the
         --  boundary delimiters are preceded by CRLF which is not part of
         --  the previous body part (RFC 2046 5.1.1 and RFC 9110 14.6).

         for K in Ranges'Range loop
            declare
               R    : constant Byte_Range := Ranges (K);
               Text : constant String :=
                        (if K = Ranges'First then "" else CRLF)
                        & "--" & Boundary & CRLF
                        & "Content-Type: " & Content_Type & CRLF
                        & "Content-Range: bytes "
                        & Image (R.First) & "-" & Image (R.Last)
                        & "/" & Image (Size) & CRLF & CRLF;
            begin
               Append ((Text'Length, Text, 0, 0));
               Append
                 ((Text_Length => 0, Text => "",
                   First => R.First, Last => R.Last));
            end;
         end loop;

         declare
            Text : constant String := CRLF & "--" & Boundary & "--" & CRLF;
         begin
            Append ((Text'Length, Text, 0, 0));
         end;
      end if;

      Resource.Reset;
   end Open;

   ----------
   -- Read --
   ----------

   overriding procedure Read
     (Resource : in out Stream_Type;
      Buffer   : out Stream_Element_Array;
      Last     : out Stream_Element_Offset)
   is
      Pos : Stream_Element_Offset := Buffer'First;
   begin
      while Pos <= Buffer'Last
        and then Resource.Current <= Resource.Segments.Last_Index
      loop
         declare
            S     : constant Segment :=
                      Resource.Segments (Resource.Current);
            Count : constant Stream_Element_Offset :=
                      Stream_Element_Offset'Min
                        (Length (S) - Resource.Offset,
                         Buffer'Last - Pos + 1);
            Got   : Stream_Element_Offset;
            --  Number of bytes read from the segment
         begin
            if S.Text_Length > 0 then
               for K in 0 .. Count - 1 loop
                  Buffer (Pos + K) :=
                    Character'Pos
                      (S.Text (Positive (Resource.Offset + K + 1)));
               end loop;

               Got := Count;

            else
               if not Resource.Positioned then
                  Set_Index (Resource.Source, S.First + Resource.Offset + 1);
                  Resource.Positioned := True;
               end if;

               declare
                  L : Stream_Element_Offset;
               begin
                  Read (Resource.Source, Buffer (Pos .. Pos + Count - 1), L);
                  Got := L - Pos + 1;
               end;
            end if;

            Pos             := Pos + Got;
            Resource.Offset := Resource.Offset + Got;
            Resource.Index  := Resource.Index + Got;

            if Resource.Offset = Length (S) then
               Resource.Current    := Resource.Current + 1;
               Resource.Offset     := 0;
               Resource.Positioned := False;
            end if;

            --  The source is shorter than expected, stop here

            exit when Got < Count;
         end;
      end loop;

      Last := Pos - 1;
   end Read;

   -----------
   -- Reset --
   -----------

   overriding procedure Reset (Resource : in out Stream_Type) is
   begin
      Resource.Set_Index (1);
   end Reset;

   ---------------
   -- Set_Index --
   ---------------

   overriding procedure Set_Index
     (Resource : in out Stream_Type;
      To       : Stream_Element_Offset)
   is
      Rest : Stream_Element_Offset :=
               Stream_Element_Offset'Min
                 (Stream_Element_Offset'Max (To, 1), Resource.Size + 1) - 1;
      --  Number of bytes before the new position
   begin
      Resource.Index      := Rest + 1;
      Resource.Current    := 1;
      Resource.Offset     := 0;
      Resource.Positioned := False;

      for S of Resource.Segments loop
         if Rest < Length (S) then
            Resource.Offset := Rest;
            return;
         end if;

         Rest := Rest - Length (S);
         Resource.Current := Resource.Current + 1;
      end loop;
   end Set_Index;

   ----------
   -- Size --
   ----------

   overriding function Size
     (Resource : Stream_Type) return Stream_Element_Offset is
   begin
      return Resource.Size;
   end Size;

end AWS.Resources.Streams.Ranges;
