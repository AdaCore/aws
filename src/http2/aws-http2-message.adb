------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                     Copyright (C) 2021-2026, AdaCore                     --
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

with Ada.Calendar;
with Ada.Characters.Handling;
with Ada.Containers;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Ada.Unchecked_Deallocation;

with AWS.Containers.Tables;
with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Continuation;
with AWS.HTTP2.HPACK;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.Headers;
with AWS.HTTP2.Stream;
with AWS.MIME;
with AWS.Resources.Streams.Memory;
with AWS.Resources.Streams.Ranges;
with AWS.Response.Set;
with AWS.Server.HTTP_Utils;
with AWS.Translator;

package body AWS.HTTP2.Message is

   use Ada.Strings.Unbounded;

   procedure Unchecked_Free is new Ada.Unchecked_Deallocation
     (Resources.Streams.Stream_Type'Class, Resources.Streams.Stream_Access);

   function To_Lower
     (Name : String) return String renames Ada.Characters.Handling.To_Lower;

   function Is_Connection_Specific (Name : String) return Boolean is
     (To_Lower (Name) in "connection" | "keep-alive" | "proxy-connection"
                       | "transfer-encoding" | "upgrade");
   --  Returns True if Name is a connection specific header, such headers
   --  must not be sent with HTTP/2 (RFC 7540 8.1.2.2 and RFC 9113 8.2.2).

   ------------
   -- Adjust --
   ------------

   overriding procedure Adjust (O : in out Object) is
      use type Utils.Counter_Access;
   begin
      if O.Ref /= null then
         O.Ref.all := @ + 1;
      end if;
   end Adjust;

   -----------------
   -- Append_Body --
   -----------------

   procedure Append_Body
     (Self : in out Object;
      Data : String) is
   begin
      if Self.M_Body = null then
         Self.M_Body := new Resources.Streams.Memory.Stream_Type;
      end if;

      Resources.Streams.Memory.Stream_Type (Self.M_Body.all).Append
        (Stream_Element_Array'(Translator.To_Stream_Element_Array (Data)));
   end Append_Body;

   procedure Append_Body
     (Self : in out Object;
      Data : Stream_Element_Array) is
   begin
      if Self.M_Body = null then
         Self.M_Body := new Resources.Streams.Memory.Stream_Type;
      end if;

      Resources.Streams.Memory.Stream_Type (Self.M_Body.all).Append (Data);
   end Append_Body;

   ------------
   -- Create --
   ------------

   function Create
     (Headers   : AWS.Headers.List;
      Data      : Stream_Element_Array;
      Stream_Id : HTTP2.Stream_Id) return Object
   is
      O : Object;
   begin
      O.Kind      := K_Request;
      O.Mode      := Response.Stream;
      O.Stream_Id := Stream_Id;

      O.Headers.Case_Sensitive (False);

      --  The connection specific headers are not sent

      for K in 1 .. Headers.Count loop
         if not Is_Connection_Specific (Headers.Get_Name (K)) then
            O.Headers.Add (Headers.Get_Name (K), Headers.Get_Value (K));
         end if;
      end loop;

      if Data'Length /= 0 then
         O.M_Body := new Resources.Streams.Memory.Stream_Type;
         Resources.Streams.Memory.Stream_Type (O.M_Body.all).Append (Data);
      end if;

      return O;
   end Create;

   function Create
     (Answer    : in out Response.Data;
      Request   : AWS.Status.Data;
      Stream_Id : HTTP2.Stream_Id) return Object
   is
      O    : Object;
      Size : Stream_Element_Offset := -1;
      --   Size of the resource

      Remove_CE : Boolean := False;
      --  To remove Content-Encoding header in case of file not
      --  found or not changed.

      Remove_CL : Boolean := False;
      --  To remove the Content-Length header of the answer when the content
      --  is some ranges of the resource.

      Range_CT  : Unbounded_String;
      --  The content type of a multipart/byteranges answer

      Status_Code : Messages.Status_Code := Response.Status_Code (Answer);

      procedure Set_Body;

      procedure Apply_Ranges (Last_Modified : String);
      --  Evaluate the Range header (RFC 9110 14.2) and change the body to
      --  the requested ranges, a single range or a multipart/byteranges body
      --  (RFC 9110 14.6). Last_Modified is used to evaluate If-Range.

      ------------------
      -- Apply_Ranges --
      ------------------

      procedure Apply_Ranges (Last_Modified : String) is
         use all type Server.HTTP_Utils.Range_Kind;

         R : constant Server.HTTP_Utils.Range_Request :=
               Server.HTTP_Utils.Get_Range_Request
                 (Request, Answer, Status_Code, Size, Last_Modified);
      begin
         case R.Kind is
            when No_Range =>
               null;

            when Satisfiable =>
               declare
                  File         : Resources.File_Type;
                  Range_Stream : constant Resources.Streams.Stream_Access :=
                                   new Resources.Streams.Ranges.Stream_Type;
               begin
                  Resources.Streams.Create (File, O.M_Body);
                  Resources.Streams.Ranges.Stream_Type (Range_Stream.all).Open
                    (File, Size, R.Ranges, Response.Content_Type (Answer),
                     Close_Source => True);
                  O.M_Body := Range_Stream;
               end;

               Status_Code := Messages.S206;
               Remove_CL := True;

               O.Headers.Add (Messages.Accept_Ranges_Token, "bytes");

               if R.Count = 1 then
                  O.Headers.Add
                    (Messages.Content_Range_Token,
                     "bytes " & Utils.Image (R.Ranges (1).First)
                     & "-" & Utils.Image (R.Ranges (1).Last)
                     & "/" & Utils.Image (Size));
               else
                  Range_CT := To_Unbounded_String
                    (MIME.Multipart_Byteranges & "; boundary="
                     & Resources.Streams.Ranges.Boundary);
               end if;

               O.Headers.Update
                 (Messages.Content_Length_Token,
                  Utils.Image (O.M_Body.Size));

            when Not_Satisfiable =>
               --  None of the ranges can be sent, the length of the content
               --  is sent instead (RFC 9110 15.5.17).

               Status_Code := Messages.S416;
               Remove_CL := True;

               O.M_Body.Close;
               Unchecked_Free (O.M_Body);

               O.Headers.Add
                 (Messages.Content_Range_Token,
                  "bytes */" & Utils.Image (Size));
               O.Headers.Update (Messages.Content_Length_Token, "0");
         end case;
      end Apply_Ranges;

      --------------
      -- Set_Body --
      --------------

      procedure Set_Body is
      begin
         O.M_Body := Response.Create_Stream
           (Answer, AWS.Status.Is_Supported (Request, Messages.GZip));

         Size := O.M_Body.Size;
      end Set_Body;

      use type Status.Request_Method;

   begin
      O.Kind      := K_Response;
      O.Stream_Id := Stream_Id;
      --  A HEAD request is answered without body. For a file the status
      --  of the file is still evaluated (If-Modified-Since) below.

      O.Mode      := (if Status.Method (Request) = Status.HEAD
                        and then Response.Mode (Answer)
                                   not in Response.File | Response.File_Once
                                        | Response.Stream
                      then Response.Header
                      else Response.Mode (Answer));

      O.Headers.Case_Sensitive (False);
      O.Headers.Names_Lowercased (True);

      O.Headers.Add (Messages.Status_Token, Messages.Image (Status_Code));

      case O.Mode is
         when Response.Message | Response.Header =>
            --  Set status code

            if O.Mode = Response.Header then
               Response.Set.Content_Length (Answer);
            else
               Set_Body;

               if Size /= Resources.Undefined_Length then
                  O.Headers.Update
                    (Messages.Content_Length_Token, Utils.Image (Size));
               end if;

               Apply_Ranges
                 (Response.Header (Answer, Messages.Last_Modified_Token));
            end if;

         when Response.File | Response.File_Once | Response.Stream =>

            declare
               use all type Server.HTTP_Utils.Resource_Status;
               use type Ada.Calendar.Time;

               File_Time : Calendar.Time;
               F_Status  : constant Server.HTTP_Utils.Resource_Status :=
                             Server.HTTP_Utils.Get_Resource_Status
                               (Request,
                                Response.Filename (Answer),
                                File_Time);

               With_Body : Boolean :=
                             Messages.With_Body (Status_Code)
                               and then Status.Method (Request)
                               /= Status.HEAD;
            begin
               --  Status code header

               case F_Status is
                  when Changed    =>
                     null;

                  when Up_To_Date =>
                     Status_Code := Messages.S304;
                     With_Body := False;
                     Remove_CE := True;

                  when Not_Found  =>
                     Status_Code := Messages.S404;
                     With_Body := False;
                     Remove_CE := True;
               end case;

               if File_Time /= Utils.AWS_Epoch
                 and then not Response.Has_Header
                                (Answer, Messages.Last_Modified_Token)
               then
                  O.Headers.Add
                    (Messages.Last_Modified_Token,
                     Messages.To_HTTP_Date (File_Time));
               end if;

               if F_Status = Changed
                 and then Status.Method (Request) = Status.HEAD
               then
                  --  The content length of the answer to a HEAD request is
                  --  the one of the GET request.

                  Response.Set.Content_Length (Answer);

               elsif With_Body then
                  Set_Body;

                  if Size /= Resources.Undefined_Length then
                     O.Headers.Update
                       (Messages.Content_Length_Token, Utils.Image (Size));
                  end if;

                  Apply_Ranges
                    (if Response.Has_Header
                          (Answer, Messages.Last_Modified_Token)
                     then Response.Header
                            (Answer, Messages.Last_Modified_Token)
                     elsif File_Time /= Utils.AWS_Epoch
                     then Messages.To_HTTP_Date (File_Time)
                     else "");
               end if;
            end;

         when Response.WebSocket =>
            raise Constraint_Error with "websocket is HTTP/1.1 only";

         when Response.Socket_Taken =>
            raise Constraint_Error with "not yet supported";

         when Response.No_Data =>
            raise Constraint_Error with "no_data should never happen";
      end case;

      declare
         List : constant AWS.Headers.List := Response.Header (Answer);
         Item : AWS.Containers.Tables.Element;
         CE   : constant String := To_Lower (Messages.Content_Encoding_Token);
         CL   : constant String := To_Lower (Messages.Content_Length_Token);
         CT   : constant String := To_Lower (Messages.Content_Type_Token);
      begin
         for J in 1 .. List.Count loop
            Item := List.Get (J);

            declare
               Name : constant String := To_Lower (To_String (Item.Name));
            begin
               --  Remove content encoding and content length on headers union
               --  if needed and always remove the status-code which must be
               --  updated.

               if (not Remove_CE or else Name /= CE)
                 and then (not Remove_CL or else Name /= CL)
                 and then (Range_CT = Null_Unbounded_String
                           or else Name /= CT)
                 and then Name /= Messages.Status_Token
                 and then not Is_Connection_Specific (Name)
               then
                  if Name in CL | CE then
                     --  Do not duplicate Content-Length and Content-Encoding
                     --  headers.

                     O.Headers.Update (Item.Name, Item.Value);

                  else
                     O.Headers.Add (Item.Name, Item.Value);
                  end if;
               end if;
            end;
         end loop;
      end;

      --  The content type of a multipart/byteranges body

      if Range_CT /= Null_Unbounded_String then
         O.Headers.Add (Messages.Content_Type_Token, To_String (Range_CT));
      end if;

      --  Set status-code

      Response.Set.Status_Code (Answer, Status_Code);
      O.Headers.Update (Messages.Status_Token, Messages.Image (Status_Code));

      return O;
   end Create;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (O : in out Object) is
      use type Utils.Counter_Access;
      C : Utils.Counter_Access := O.Ref;
   begin
      if C /= null then
         O.Ref := null;

         C.all := @ - 1;

         if C.all = 0 then
            if O.M_Body /= null then
               O.M_Body.Close;
               Unchecked_Free (O.M_Body);
            end if;

            O.Headers.Reset;
            Utils.Unchecked_Free (C);
         end if;
      end if;
   end Finalize;

   ----------------
   -- Initialize --
   ----------------

   overriding procedure Initialize (O : in out Object) is
   begin
      O.Ref := new Natural'(1);
   end Initialize;

   ---------------
   -- To_Frames --
   ---------------

   function To_Frames
     (Self   : in out Object;
      Ctx    : Server.Context.Object;
      Stream : HTTP2.Stream.Object)
      return AWS.HTTP2.Frame.List.Object
   is
      FCW  : Natural :=
               Integer'Max
                 (0,
                  Integer'Min
                    (Stream.Flow_Control_Window,
                     Ctx.Settings.Flow_Control_Window));
      --  Current flow control window, the corresponds to the max frame data
      --  content that will be sent. That is, the returns list will not exeed
      --  this value, the remaining frames will be created during a second call
      --  if More_Frames returns True.
      --
      --  A flow control window can be negative after a change of the initial
      --  window size (RFC 7540 6.9.2), no DATA frame can be sent until it is
      --  positive again.

      List : Frame.List.Object;
      --  The list of created frames

      Headers_Now : constant Boolean := not Self.H_Sent;
      --  Set if the header frames are created by this call

      procedure Handle_Headers (Headers : AWS.Headers.List);
      --  Create the header frames

      procedure From_Stream;
      --  Creates the data frame Self.Stream

      procedure Create_Data_Frame
        (Content   : Stream_Element_Array;
         Next_Size : in out Stream_Element_Count);
      --  Create a new data frame from Content

      -----------------------
      -- Create_Data_Frame --
      -----------------------

      procedure Create_Data_Frame
        (Content   : Stream_Element_Array;
         Next_Size : in out Stream_Element_Count) is
      begin
         if Next_Size = 0 then
            Self.B_Sent := True;
         end if;

         List.Append
           (Frame.Data.Create
              (Stream.Identifier, new Stream_Element_Array'(Content),
               End_Stream => Next_Size = 0));

         FCW := @ - Content'Length;

         if FCW < Natural (Next_Size) then
            Next_Size := Stream_Element_Count (FCW);
         end if;
      end Create_Data_Frame;

      -----------------
      -- From_Stream --
      -----------------

      procedure From_Stream is

         File : Resources.File_Type;

         procedure Send_File is new Server.HTTP_Utils.Send_File_G
           (Create_Data_Frame);

         function Chunk_Size return Stream_Element_Count is
           (Stream_Element_Count
              (Positive'Min
                 (FCW,
                  Positive (Ctx.Settings.Max_Frame_Size (Connection.Peer)))));

      begin
         Resources.Streams.Create (File, Self.M_Body);

         Send_File
           (Ctx.HTTP, Ctx.Line, File,
            Start      => Stream_Element_Offset (Self.Sent) + 1,
            Chunk_Size => Chunk_Size,
            Length     => Resources.Content_Length_Type (Self.Sent));
      end From_Stream;

      --------------------
      -- Handle_Headers --
      --------------------

      procedure Handle_Headers (Headers : AWS.Headers.List) is
         use type Frame.Flags_Type;

         Block    : constant Stream_Element_Array :=
                      HPACK.Encode (Ctx.Tab_Enc, Ctx.Settings, Headers);
         --  The whole header block, it is split into frames below

         Max_Size : constant Stream_Element_Count :=
                      Stream_Element_Count
                        (Connection.Max_Frame_Size
                           (Ctx.Settings.all, Connection.Peer));
         First    : Stream_Element_Offset := Block'First;
         Last     : Stream_Element_Offset;
      begin
         if Debug then
            for K in 1 .. Headers.Count loop
               Text_IO.Put_Line
                 ("#hs " & String'(Headers.Get_Name (K))
                  & ' ' & String'(Headers.Get_Value (K)));
            end loop;
         end if;

         --  The header block is sent in a HEADERS frame followed by as many
         --  CONTINUATION frames as needed, each frame being at most of the
         --  peer's maximum frame size (RFC 7540 4.2 and 6.10). The END_STREAM
         --  flag can only be set on the HEADERS frame (RFC 7540 8.1).

         loop
            Last := Stream_Element_Offset'Min
                      (First + Max_Size - 1, Block'Last);

            if First = Block'First then
               List.Append
                 (Frame.Headers.Create
                    (Stream.Identifier, Block (First .. Last),
                     Flags => (if Last = Block'Last
                               then Frame.End_Headers_Flag
                               else 0)
                              or (if Self.Has_Body
                                  then 0
                                  else Frame.End_Stream_Flag)));
            else
               List.Append
                 (Frame.Continuation.Create
                    (Stream.Identifier, Block (First .. Last),
                     End_Headers => Last = Block'Last));
            end if;

            exit when Last >= Block'Last;

            First := Last + 1;
         end loop;
      end Handle_Headers;

   begin
      if not Self.H_Sent then
         if not Self.Headers.Exist (Messages.Content_Length_Token)
           and then Self.M_Body /= null
         then
            declare
               Size : constant Stream_Element_Offset := Self.M_Body.Size;
            begin
               if Size /= Resources.Undefined_Length then
                  Self.Headers.Add
                    (To_Lower (Messages.Content_Length_Token),
                     Utils.Image (Size));
               end if;
            end;
         end if;

         Handle_Headers (Self.Headers);
         Self.H_Sent := True;
      end if;

      if Self.Has_Body and then not Self.B_Sent then
         declare
            Count : constant Ada.Containers.Count_Type := List.Length;
            Empty : Boolean;
            --  Set if the remaining body is empty
         begin
            if FCW > 0 then
               From_Stream;

               --  No DATA frame has been created while the flow-control
               --  window is open, so the remaining body is empty.

               Empty := List.Length = Count and then not Self.B_Sent;

            else
               --  No flow-control window, the remaining body can only be
               --  sent if empty as this does not need any window (RFC 7540
               --  6.9 and 6.9.1).

               Empty := Self.M_Body.End_Of_File;
            end if;

            --  The stream must still be ended: the END_STREAM flag is set on
            --  the HEADERS frame if created by this call, even if followed by
            --  CONTINUATION frames (RFC 7540 6.2), otherwise an empty DATA
            --  frame is sent.

            if Empty then
               Self.B_Sent := True;

               if Headers_Now then
                  List (List.First_Index).Set_Flag (Frame.End_Stream_Flag);
               else
                  List.Append
                    (Frame.Data.Create
                       (Stream.Identifier,
                        new Stream_Element_Array'(1 .. 0 => 0),
                        End_Stream => True));
               end if;
            end if;
         end;
      end if;

      return List;
   end To_Frames;

end AWS.HTTP2.Message;
