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

pragma Ada_2022;

--  A stream returning the content of some ranges of a resource, as sent in a
--  206 (Partial Content) answer (RFC 9110 15.3.7). For a single range the
--  content is the data of the range, for multiple ranges it is a
--  multipart/byteranges body (RFC 9110 14.6) whose boundary is Boundary.

private with Ada.Containers.Indefinite_Vectors;

package AWS.Resources.Streams.Ranges is

   type Byte_Range is record
      First, Last : Stream_Element_Offset;
   end record;
   --  A range of bytes, the positions start at 0 (RFC 9110 14.1.2)

   type Byte_Range_Array is array (Positive range <>) of Byte_Range;

   Boundary : constant String := "aws_range_separator";
   --  The boundary of the multipart/byteranges body

   type Stream_Type is new Streams.Stream_Type with private;

   procedure Open
     (Resource     : in out Stream_Type;
      Source       : File_Type;
      Size         : Stream_Element_Offset;
      Ranges       : Byte_Range_Array;
      Content_Type : String;
      Close_Source : Boolean)
     with Pre => Ranges'Length > 0
                 and then (for all R of Ranges =>
                             R.First in 0 .. R.Last and then R.Last < Size);
   --  Open a stream for the given ranges of the Source resource of the given
   --  size. Content_Type is the content type of the resource, used in the
   --  multipart body parts. Source is closed with Resource if Close_Source
   --  is set.

   overriding function End_Of_File (Resource : Stream_Type) return Boolean;

   overriding procedure Read
     (Resource : in out Stream_Type;
      Buffer   : out Stream_Element_Array;
      Last     : out Stream_Element_Offset);

   overriding procedure Reset (Resource : in out Stream_Type);

   overriding procedure Set_Index
     (Resource : in out Stream_Type;
      To       : Stream_Element_Offset);

   overriding procedure Close (Resource : in out Stream_Type);

   overriding function Size
     (Resource : Stream_Type) return Stream_Element_Offset;

private

   type Segment (Text_Length : Natural) is record
      Text        : String (1 .. Text_Length);
      First, Last : Stream_Element_Offset := 0;
   end record;
   --  A part of the content: a text (body part headers or boundary) if
   --  Text_Length is not 0, otherwise the range First .. Last of the source.

   package Segment_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, Segment);

   type Stream_Type is new Streams.Stream_Type with record
      Source       : File_Type;
      Close_Source : Boolean := True;
      Segments     : Segment_Vectors.Vector;
      Size         : Stream_Element_Offset := 0;
      Index        : Stream_Element_Offset := 1;
      --  Position of the next byte to read
      Current      : Positive := 1;
      --  Segment of the next byte to read
      Offset       : Stream_Element_Offset := 0;
      --  Offset of the next byte to read in the current segment
      Positioned   : Boolean := False;
      --  Set when the source is positioned for the current segment
   end record;

end AWS.Resources.Streams.Ranges;
