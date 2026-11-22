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

--  A response body stream which, like a pipe, only reports its end once the
--  producer has been closed, after the last data have been read.

with Ada.Streams;

with AWS.Resources.Streams;

package Late_EOF is

   use Ada.Streams;

   type Stream_Type is new AWS.Resources.Streams.Stream_Type with private;

   overriding function End_Of_File (Resource : Stream_Type) return Boolean;

   overriding procedure Read
     (Resource : in out Stream_Type;
      Buffer   : out Stream_Element_Array;
      Last     : out Stream_Element_Offset);

   overriding procedure Reset (Resource : in out Stream_Type) is null;

   overriding procedure Set_Index
     (Resource : in out Stream_Type;
      To       : Stream_Element_Offset) is null;

   overriding procedure Close (Resource : in out Stream_Type) is null;

   procedure Close_Producer;
   --  The end of all streams is now reported once their data have been read

   Data_Size : constant := 100;
   --  Size of the data returned by a stream

private

   type Stream_Type is new AWS.Resources.Streams.Stream_Type with record
      Read_Done : Boolean := False;
   end record;

end Late_EOF;
