------------------------------------------------------------------------------
--                              Ada Web Server                              --
--                                                                          --
--                     Copyright (C) 2000-2026, AdaCore                     --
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

with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Strings.Maps.Constants;
with Ada.Unchecked_Deallocation;

with GNAT.SHA256;

with AWS.Headers;
with AWS.Headers.Values;
with AWS.Messages;
with AWS.Net.Buffered;
with AWS.Parameters;
with AWS.Resources.Streams.Memory.ZLib;
with AWS.Server;
with AWS.Translator;
with AWS.URL.Set;
with AWS.Utils;
with ZLib;

package body AWS.Status.Set is

   use Ada.Strings;

   procedure Authorization (D : in out Data);
   --  Parse the Authorization parameters from the Authorization header value

   procedure Create_Stream (D : in out Data)
     with Pre  => D.Binary_Data = null,
          Post => D.Binary_Data /= null;
   --  Create the in-memory stream used to store the message data. This stream
   --  is either standard or compressed to support GZip content-encoding.

   function Create_Private_Hash
     (SID : AWS.Session.Id) return GNAT.SHA256.Message_Digest with Inline;
   --  Returns the binary private digest for the SID

   -------------------
   -- Add_Parameter --
   -------------------

   procedure Add_Parameter
     (D           : in out Data;
      Name, Value : String;
      Decode      : Boolean := True;
      Replace     : Boolean := False) is
   begin
      Add_Parameter
        (D       => D,
         Name    => To_Unbounded_String (Name),
         Value   => To_Unbounded_String (Value),
         Decode  => Decode,
         Replace => Replace);
   end Add_Parameter;

   procedure Add_Parameter
     (D           : in out Data;
      Name, Value : Unbounded_String;
      Decode      : Boolean := True;
      Replace     : Boolean := False) is
   begin
      if Replace then
         AWS.URL.Set.Parameters (D.URI'Access).all.Update
           (Name, Value, Decode);
      else
         AWS.URL.Set.Parameters (D.URI'Access).all.Add (Name, Value, Decode);
      end if;
   end Add_Parameter;

   --------------------
   -- Add_Parameters --
   --------------------

   procedure Add_Parameters (D : in out Data; Parameters : String) is
   begin
      AWS.URL.Set.Parameters (D.URI'Access).all.Add (Parameters);
   end Add_Parameters;

   -----------------
   -- Append_Body --
   -----------------

   procedure Append_Body
     (D      : in out Data;
      Buffer : Stream_Element_Array;
      Trim   : Boolean := False) is
   begin
      if D.Binary_Data = null then
         Create_Stream (D);
      end if;

      D.Binary_Data.Append (Buffer, Trim);
   end Append_Body;

   -----------------
   -- Attachments --
   -----------------

   procedure Attachments
     (D : in out Data; Attachments : AWS.Attachments.List) is
   begin
      D.Attachments := Attachments;
   end Attachments;

   ------------------
   -- Authenticate --
   ------------------

   procedure Authenticate
     (D                      : in out Data;
      Authorization_Mode     : Authorization_Type;
      Authorization_Name     : String;
      Authorization_Password : String) is
   begin
      D.Auth_Mode     := Authorization_Mode;
      D.Auth_Name     := To_Unbounded_String (Authorization_Name);
      D.Auth_Password := To_Unbounded_String (Authorization_Password);
   end Authenticate;

   -------------------
   -- Authorization --
   -------------------

   procedure Authorization (D : in out Data) is

      Header_Value : constant String :=
                       AWS.Headers.Get
                         (D.Header, Messages.Authorization_Token);

      procedure Named_Value (Name, Value : String; Quit : in out Boolean);

      procedure Value (Item : String; Quit : in out Boolean);

      -----------------
      -- Named_Value --
      -----------------

      procedure Named_Value (Name, Value : String; Quit : in out Boolean) is

         type Digest_Attribute
            is (Username, Realm, Nonce, NC, CNonce,
                QOP, URI, Response, Algorithm);
         --  The enumeration type is using to be able to
         --  use the name in the case statement.
         --  The case statement has usially faster implementation.

         Attribute : Digest_Attribute;

         function "+" (Item : String) return Unbounded_String
           renames To_Unbounded_String;

      begin
         begin
            Attribute := Digest_Attribute'Value (Name);
         exception
            when Constraint_Error =>
               --  Ignoring unrecognized attribute
               return;
         end;

         --  Check if the attributes is for the Digest authenticatio schema.
         --  AWS does not support other authentication schemas with attributes
         --  now.

         if D.Auth_Mode /= Digest then
            Quit := True;
         end if;

         case Attribute is
            when Username  => D.Auth_Name     := +Value;
            when Realm     => D.Auth_Realm    := +Value;
            when NC        => D.Auth_NC       := +Value;
            when CNonce    => D.Auth_CNonce   := +Value;
            when QOP       => D.Auth_QOP      := +Value;
            when Nonce     => D.Auth_Nonce    := +Value;
            when Response  => D.Auth_Response := +Value;
            when URI       => D.Auth_URI      := +Value;
            when Algorithm =>
               if Value /= "MD5" then
                  raise Constraint_Error
                    with "Only MD5 algorithm is supported.";
               end if;
         end case;
      end Named_Value;

      -----------
      -- Value --
      -----------

      procedure Value (Item : String; Quit : in out Boolean) is
         Upper_Item : constant String :=
                        Characters.Handling.To_Upper (Item);
      begin
         if Upper_Item = "BASIC" then
            D.Auth_Mode := Basic;

            Quit := True;

            --  We could not continue to parse Basic authentication
            --  by the regular way, because next value is Base64 encoded
            --  "username:password", it is possibe to have symbol '=' there,
            --  our parser could think that it is name/value delimiter.

            declare
               Auth_Str : constant String :=
                            Translator.To_String
                              (Translator.Base64_Decode
                                 (Header_Value
                                    (Item'Length + 2 .. Header_Value'Last)));

               Delimit  : constant Natural := Fixed.Index (Auth_Str, ":");
            begin
               if Delimit = 0 then
                  D.Auth_Name := To_Unbounded_String (Auth_Str);

               else
                  D.Auth_Name :=
                    To_Unbounded_String (Auth_Str (1 .. Delimit - 1));
                  D.Auth_Password :=
                    To_Unbounded_String
                      (Auth_Str (Delimit + 1 .. Auth_Str'Last));
               end if;
            end;

         elsif Upper_Item = "DIGEST" then
            D.Auth_Mode := Digest;
         end if;
      end Value;

      procedure Parse is new AWS.Headers.Values.Parse (Value, Named_Value);

   begin
      Parse (Header_Value);
   end Authorization;

   ------------
   -- Binary --
   ------------

   procedure Binary (D : in out Data; Parameter : Stream_Element_Array) is
   begin
      if D.Binary_Data = null then
         Create_Stream (D);

      else
         --  Clear previous data if exists

         D.Binary_Data.Clear;
      end if;

      --  "Trim => True" mean don't remain allocated space at the end of
      --  internal buffer for next data because this routine designed to put
      --  all data at once.

      D.Binary_Data.Append (Parameter, Trim => True);
   end Binary;

   -------------------------------
   -- Case_Sensitive_Parameters --
   -------------------------------

   procedure Case_Sensitive_Parameters (D : in out Data; Mode : Boolean) is
   begin
      AWS.URL.Set.Parameters (D.URI'Access).all.Case_Sensitive (Mode);
   end Case_Sensitive_Parameters;

   -----------------------
   -- Clear_Attachments --
   -----------------------

   procedure Clear_Attachments (D : in out Data) is
   begin
      AWS.Attachments.Reset (D.Attachments, Delete_Files => True);
   end Clear_Attachments;

   ---------------------
   -- Connection_Data --
   ---------------------

   procedure Connection_Data
     (D        : in out Data;
      Host     : String;
      Port     : Positive;
      Security : Boolean) is
   begin
      AWS.URL.Set.Connection_Data (D.URI, Host, Port, Security);
   end Connection_Data;

   --------------------------
   -- Content_Length_Value --
   --------------------------

   function Content_Length_Value
     (Value : String) return Stream_Element_Offset
   is
      use Ada.Strings.Fixed;
      use Ada.Strings.Maps;

      OWS    : constant Character_Set := To_Set (' ' & ASCII.HT);
      Max    : constant := 18;
      --  Maximum number of digits, any such value fits into
      --  Stream_Element_Count.
      First  : Positive := Value'First;
      Sep    : Natural;
      Length : Stream_Element_Offset := -1;
   begin
      loop
         Sep := Index (Value (First .. Value'Last), ",");

         declare
            Item : constant String :=
                     Trim
                       (Value
                          (First .. (if Sep = 0 then Value'Last else Sep - 1)),
                        OWS, OWS);
         begin
            if not Utils.Is_Number (Item)
              or else Item'Length > Max
              or else (Length >= 0
                       and then Stream_Element_Offset'Value (Item) /= Length)
            then
               return -1;
            end if;

            Length := Stream_Element_Offset'Value (Item);
         end;

         exit when Sep = 0;

         First := Sep + 1;
      end loop;

      return Length;
   end Content_Length_Value;

   -------------------------
   -- Create_Private_Hash --
   -------------------------

   function Create_Private_Hash
     (SID : AWS.Session.Id) return GNAT.SHA256.Message_Digest
   is
      P_Key   : constant String  := AWS.Session.Private_Key (SID);
      L_SID   : constant String  := AWS.Session.Image (SID);
      Context : SHA256.Context   := SHA256.HMAC_Initial_Context (P_Key);
   begin
      SHA256.Update (Context, L_SID);
      return SHA256.Digest (Context);
   end Create_Private_Hash;

   -------------------
   -- Create_Stream --
   -------------------

   procedure Create_Stream (D : in out Data) is
   begin
      if AWS.Headers.Get
           (D.Header, Messages.Content_Encoding_Token) = "gzip"
      then
         D.Binary_Data := new Resources.Streams.Memory.ZLib.Stream_Type;
         Resources.Streams.Memory.ZLib.Stream_Type
           (D.Binary_Data.all).Inflate_Initialize (Header => ZLib.GZip);

      else
         D.Binary_Data := new Resources.Streams.Memory.Stream_Type;
      end if;
   end Create_Stream;

   ------------------------
   -- Decoded_Size_Limit --
   ------------------------

   procedure Decoded_Size_Limit
     (D     : in out Data;
      Limit : Stream_Element_Offset) is
   begin
      if D.Binary_Data = null then
         Create_Stream (D);
      end if;

      if D.Binary_Data.all
           in Resources.Streams.Memory.ZLib.Stream_Type'Class
      then
         Resources.Streams.Memory.ZLib.Stream_Type
           (D.Binary_Data.all).Set_Size_Limit (Limit);
      end if;
   end Decoded_Size_Limit;

   -------------------------
   -- Delete_Idle_Session --
   -------------------------

   procedure Delete_Idle_Session (D : in out Data) is
   begin
      if D.Session_Created
        and then AWS.Session.Delete_If_Empty (D.Session_Id)
      then
         D.Session_Created := False;
      end if;
   end Delete_Idle_Session;

   ----------------
   -- Flush_Body --
   ----------------

   procedure Flush_Body (D : in out Data) is
   begin
      if D.Binary_Data /= null
        and then D.Binary_Data.all
                   in Resources.Streams.Memory.ZLib.Stream_Type'Class
      then
         Resources.Streams.Memory.ZLib.Stream_Type
           (D.Binary_Data.all).Flush;
      end if;
   end Flush_Body;

   ----------
   -- Free --
   ----------

   procedure Free (D : in out Data) is
      procedure Unchecked_Free is new Ada.Unchecked_Deallocation
        (Resources.Streams.Memory.Stream_Type'Class, Memory_Stream_Access);
   begin
      if D.Binary_Data /= null then
         D.Binary_Data.Close;
         Unchecked_Free (D.Binary_Data);
      end if;

      AWS.Attachments.Reset (D.Attachments, Delete_Files => True);
   end Free;

   -------------
   -- Headers --
   -------------

   procedure Headers (D : in out Data; Headers : AWS.Headers.List) is
   begin
      D.Header := Headers;
   end Headers;

   ----------------
   -- Is_Chunked --
   ----------------

   function Is_Chunked (D : Data) return Boolean is
   begin
      return Messages.Is_Chunked
        (AWS.Headers.Get_Values (D.Header, Messages.Transfer_Encoding_Token));
   end Is_Chunked;

   ----------------
   -- Keep_Alive --
   ----------------

   procedure Keep_Alive (D : in out Data; Flag : Boolean) is
   begin
      D.Keep_Alive := Flag;
   end Keep_Alive;

   ----------------
   -- Parameters --
   ----------------

   procedure Parameters (D : in out Data; Set : AWS.Parameters.List) is
   begin
      AWS.URL.Set.Parameters (D.URI, Set);
   end Parameters;

   --------------------------
   -- Parameters_From_Body --
   --------------------------

   procedure Parameters_From_Body
     (D : in out Data; Boundary : String := "")
   is
      use AWS.Resources.Streams;

      R : constant not null access Memory.Stream_Type'Class :=
            D.Binary_Data;
   begin
      D.Binary_Data.Reset;

      if Boundary /= "" then
         Look_Boundary : loop
            declare
               Line : constant String := R.Get_Line;
            begin
               if Line = Boundary then
                  --  Boundary found, skip headers until empty line found
                  loop
                     declare
                        Line : constant String := R.Get_Line;
                     begin
                        exit Look_Boundary when Line = "";
                     end;
                  end loop;
               end if;
            end;
         end loop Look_Boundary;
      end if;

      --  Now parse body to set parameters

      AWS.URL.Set.Parameters (D.URI'Access).all.Add (R.all);
   end Parameters_From_Body;

   --------------
   -- Protocol --
   --------------

   procedure Protocol (D : in out Data; State : Protocol_State) is
   begin
      D.Protocol := State;
   end Protocol;

   -----------
   -- Query --
   -----------

   procedure Query (D : in out Data; Parameters : String) is
      P : constant not null access AWS.Parameters.List :=
            AWS.URL.Set.Parameters (D.URI'Access);
   begin
      if P.Count > 0 then
         raise Program_Error with "Could not set HTTP Query twice";
      end if;

      D.Query := To_Unbounded_String (Parameters);

      P.Add (Parameters);
   end Query;

   ---------------
   -- Read_Body --
   ---------------

   procedure Read_Body
     (Socket            : Net.Socket_Type'Class;
      D                 : in out Data;
      Bytes_Remaining   : in out Stream_Element_Offset;
      Upload_Size_Limit : Stream_Element_Count;
      Boundary          : String := "")
   is
      procedure Check_Size with Inline;
      --  Raise Upload_Size_Limit_Error if the number of bytes received
      --  exceeds the upload limit. This must be called each time data is
      --  added to the body otherwise a body which size is unknown in advance
      --  (chunked transfer encoding or multipart) can be used to bypass the
      --  limit.

      ----------------
      -- Check_Size --
      ----------------

      procedure Check_Size is
      begin
         if Bytes_Remaining < 0 then
            raise Upload_Size_Limit_Error
              with "Server upload size limit exceeded, bytes received :"
                & Stream_Element_Offset'Image
                    (Upload_Size_Limit - Bytes_Remaining);
         end if;
      end Check_Size;

      procedure Read_Whole_Body;
      --  Read the whole body (Content_Length octets)

      ---------------------
      -- Read_Whole_Body --
      ---------------------

      procedure Read_Whole_Body is

         procedure Read_Chunk (Size : Stream_Element_Offset);
         --  Read a chunk of data of the given Size, the corresponding data is
         --  added into the Binary_Data.

         function Chunk_Size (Line : String) return Stream_Element_Offset;
         --  Returns the chunk size from a chunk size line, the chunk
         --  extensions are ignored (RFC 9112 7.1 and 7.1.1). Raises
         --  Message_Framing_Error if the chunk size is not valid.

         ----------------
         -- Chunk_Size --
         ----------------

         function Chunk_Size (Line : String) return Stream_Element_Offset is
            use Ada.Strings.Fixed;
            use Ada.Strings.Maps;

            Max  : constant := 15;
            --  Maximum number of hexadecimal digits, any such value fits
            --  into Stream_Element_Offset.

            Ext  : constant Natural := Index (Line, ";");
            Size : constant String :=
                     Trim
                       (Line
                          (Line'First
                           .. (if Ext = 0 then Line'Last else Ext - 1)),
                        Left  => Null_Set,
                        Right => To_Set (' ' & ASCII.HT));
         begin
            --  chunk-size = 1*HEXDIG, it can be followed by white spaces
            --  before the chunk extensions.

            if Size'Length = 0
              or else Size'Length > Max
              or else not (for all C of Size =>
                             Is_In (C, Constants.Hexadecimal_Digit_Set))
            then
               raise Message_Framing_Error with "invalid chunk size: " & Line;
            end if;

            return Stream_Element_Offset'Value ("16#" & Size & '#');
         end Chunk_Size;

         ----------------
         -- Read_Chunk --
         ----------------

         procedure Read_Chunk (Size : Stream_Element_Offset) is
            Buffer : Stream_Element_Array (1 .. 4096);
            Rest   : Stream_Element_Offset := Size;
         begin
            while Rest > Buffer'Length loop
               Rest := Rest - Buffer'Length;
               Net.Buffered.Read (Socket, Buffer);
               D.Binary_Data.Append (Buffer);

               Bytes_Remaining := @ - Buffer'Length;
               Check_Size;
            end loop;

            Net.Buffered.Read (Socket, Buffer (1 .. Rest));
            D.Binary_Data.Append (Buffer (1 .. Rest), Trim => True);

            Bytes_Remaining := @ - Rest;
            Check_Size;
         end Read_Chunk;

      begin
         if Is_Chunked (D) then
            --  A chuncked message is written on the stream as list of data
            --  chunk. Each chunk has the following format:
            --
            --  <N : the chunk size in hexadecimal> CRLF
            --  <N * BYTES : the data> CRLF
            --
            --  The termination chunk is:
            --
            --  0 CRLF
            --  CRLF
            --

            Read_Chunks : loop
               declare
                  C_Size : constant Stream_Element_Offset :=
                             Chunk_Size (Net.Buffered.Get_Line (Socket));
                  CRLF   : Stream_Element_Array (1 .. 2);
               begin
                  if C_Size = 0 then
                     --  We reached the last chunk, read the trailer section
                     --  until the empty line ending the message (RFC 9112
                     --  7.1.2). The trailer fields are discarded, they are
                     --  accounted for the upload size limit.

                     loop
                        declare
                           Line : constant String :=
                                    Net.Buffered.Get_Line (Socket);
                        begin
                           exit Read_Chunks when Line = "";

                           Bytes_Remaining := @ - (Line'Length + 2);
                           Check_Size;
                        end;
                     end loop;
                  end if;

                  Read_Chunk (Size => C_Size);

                  --  The chunk data must be followed by CRLF, otherwise the
                  --  chunk size does not correspond to the data (RFC 9112
                  --  7.1).

                  Net.Buffered.Read (Socket, CRLF);

                  if CRLF /= [Character'Pos (ASCII.CR),
                              Character'Pos (ASCII.LF)]
                  then
                     raise Message_Framing_Error
                       with "chunk data not followed by CRLF";
                  end if;
               end;
            end loop Read_Chunks;

         else
            Read_Chunk (Size => Stream_Element_Offset (D.Content_Length));
         end if;
      end Read_Whole_Body;

   begin
      --  With a Content-Encoding (gzip) the body is decoded while being
      --  stored, its size can then be far above the number of bytes received.
      --  The upload size limit is enforced on the decoded size too while
      --  decoding.

      Decoded_Size_Limit (D, Upload_Size_Limit);

      if Boundary = "" then
         Read_Whole_Body;

         --  The whole body has been received, complete the decoding while
         --  the upload size limit is checked (all the decoded data must be
         --  checked against the limit, RFC 9110 15.5.14).

         Flush_Body (D);

      else
         begin
            declare
               Content : constant Stream_Element_Array :=
                           Net.Buffered.Read_Until
                             (Socket,
                              Translator.To_Stream_Element_Array (Boundary));
            begin
               if Content'Length > Boundary'Length + 2 then
                  D.Binary_Data.Append
                    (Content
                       (Content'First .. Content'Last - Boundary'Length - 2),
                     Trim => True);
                  --  Boundary'Length - 2 to remove the boundary and also the
                  --  CRLF (before the boundary) which is not part of the body.
               end if;

               --  Read_Until is only limited by the input line size limit so
               --  the upload size limit has to be checked explicitly here.

               Bytes_Remaining := @ - Content'Length;
               Check_Size;
            end;

         exception
            when E : Net.Buffered.Data_Overflow =>
               --  Read_Until has read more than the input line size limit
               --  without finding the boundary. If the bytes read are above
               --  the upload size limit, this must be reported as such and
               --  not as a too long line.

               Bytes_Remaining := @ - Net.Buffered.Data_Overflow_Size (E);
               Check_Size;
               raise;
         end;
      end if;
   end Read_Body;

   -----------------
   -- Read_Header --
   -----------------

   procedure Read_Header (Socket : Net.Socket_Type'Class; D : in out Data) is
   begin
      D.Header.Read (Socket);
      Update_Data_From_Header (D);
   end Read_Header;

   -------------
   -- Request --
   -------------

   procedure Request
     (D            : in out Data;
      Method       : String;
      URI          : String;
      HTTP_Version : String;
      Target       : String := "")
   is
      function Get_Path (Target : String) return String;
      --  Returns the path in Target, which is either an absolute path or an
      --  absolute URI (RFC 9112, 3.2.1 and 3.2.2). Other forms have no path
      --  and are returned as-is.

      --------------
      -- Get_Path --
      --------------

      function Get_Path (Target : String) return String is
         Query : constant Natural := Strings.Fixed.Index (Target, "?");
         Last  : constant Natural :=
                   (if Query = 0 then Target'Last else Query - 1);
         First : Natural;
      begin
         if Target = "" or else Target (Target'First) = '/' then
            return Target (Target'First .. Last);
         end if;

         First := Strings.Fixed.Index (Target (Target'First .. Last), "://");

         if First = 0 then
            return Target (Target'First .. Last);
         end if;

         First := Strings.Fixed.Index (Target (First + 3 .. Last), "/");

         return (if First = 0 then "/" else Target (First .. Last));
      end Get_Path;

   begin
      D.Calendar_Time  := Ada.Calendar.Clock;
      D.Monotonic_Time := Real_Time.Clock;

      --  Method is case sensitive

      if Method = Messages.Options_Token then
         D.Method := Status.OPTIONS;

      elsif Method = Messages.Get_Token then
         D.Method := Status.GET;

      elsif Method = Messages.Head_Token then
         D.Method := Status.HEAD;

      elsif Method = Messages.Post_Token then
         D.Method := Status.POST;

      elsif Method = Messages.Put_Token then
         D.Method := Status.PUT;

      elsif Method = Messages.Delete_Token then
         D.Method := Status.DELETE;

      elsif Method = Messages.Trace_Token then
         D.Method := Status.TRACE;

      elsif Method = Messages.Connect_Token then
         D.Method := Status.CONNECT;

      elsif Method = Messages.Patch_Token then
         D.Method := Status.PATCH;

      else
         D.Method := Status.EXTENSION_METHOD;
      end if;

      D.Method_String := To_Unbounded_String (Method);
      D.HTTP_Version  := To_Unbounded_String (HTTP_Version);

      if HTTP_Version in HTTP_10 | HTTP_11 then
         D.Protocol := HTTP_1;
      elsif HTTP_Version = HTTP_2 then
         D.Protocol := H2;
      end if;

      --  Parse URI and keep parameters case sensitivity flag

      AWS.URL.Set.Parse (D.URI, URI, False, False);

      D.Encoded_Path := To_Unbounded_String
        (Get_Path (if Target = "" then URI else Target));
   end Request;

   -----------
   -- Reset --
   -----------

   procedure Reset (D : in out Data) is
   begin
      Free (D);

      D.Socket            := null;
      D.Peername          := Null_Unbounded_String;
      D.Protocol          := HTTP_1;
      D.Method            := GET;
      D.Method_String     := Null_Unbounded_String;
      D.Query             := Null_Unbounded_String;
      D.HTTP_Version      := Null_Unbounded_String;
      D.Encoded_Path      := Null_Unbounded_String;
      D.Content_Length    := 0;
      D.Auth_Mode         := None;
      D.Auth_Name         := Null_Unbounded_String;
      D.Auth_Password     := Null_Unbounded_String;
      D.Auth_Realm        := Null_Unbounded_String;
      D.Auth_Nonce        := Null_Unbounded_String;
      D.Auth_NC           := Null_Unbounded_String;
      D.Auth_CNonce       := Null_Unbounded_String;
      D.Auth_QOP          := Null_Unbounded_String;
      D.Auth_URI          := Null_Unbounded_String;
      D.Auth_Response     := Null_Unbounded_String;
      D.Session_Id        := AWS.Session.No_Session;
      D.Session_Private   := No_Session_Private;
      D.Session_Created   := False;
      D.Session_Timed_Out := False;
      D.SOAP_Action       := False;
      D.Uploaded          := False;
      D.Monotonic_Time    := Ada.Real_Time.Time_First;

      D.Header.Reset;
      AWS.URL.Set.Parameters (D.URI'Access).all.Reset;
   end Reset;

   -------------
   -- Session --
   -------------

   procedure Session (D : in out Data) is
   begin
      D.Session_Id      := AWS.Session.Create;

      --  Create the session's private key

      D.Session_Private := Create_Private_Hash (D.Session_Id);

      D.Session_Created := True;
   end Session;

   -----------------------
   -- Session_Timed_Out --
   -----------------------

   procedure Session_Timed_Out (D : in out Data; Timed_Out : Boolean) is
   begin
      D.Session_Timed_Out := Timed_Out;
   end Session_Timed_Out;

   ------------
   -- Socket --
   ------------

   procedure Socket (D : in out Data; Sock : Net.Socket_Access) is
   begin
      D.Socket   := Sock;
      D.Peername := To_Unbounded_String (Net.Peer_Addr (Sock.all));
   end Socket;

   -----------------------------
   -- Update_Data_From_Header --
   -----------------------------

   procedure Update_Data_From_Header (D : in out Data) is
      AWS_Session_Name      : constant String := Server.Session_Name;
      AWS_Session_Priv_Name : constant String := Server.Session_Private_Name;
   begin
      Authorization (D);

      if AWS.Headers.Exist (D.Header, Messages.Content_Length_Token) then
         --  The Content-Length value must be a number. A list of the same
         --  number, from several headers or a comma separated list, is
         --  accepted. Any other value makes the message framing invalid
         --  (RFC 9110 8.6 and RFC 9112 6.3).

         declare
            Values : constant String :=
                       AWS.Headers.Get_Values
                         (D.Header, Messages.Content_Length_Token);
            Length : constant Stream_Element_Offset :=
                       Content_Length_Value (Values);
         begin
            if Length < 0 then
               raise Message_Framing_Error
                 with "invalid Content-Length header: " & Values;
            end if;

            D.Content_Length := Length;
         end;

      --  Special case for the websockets draft76: even though there is no
      --  Content-Length header, the message contains 8 bytes that are part
      --  of the challenge and must be available to AWS.

      elsif AWS.Headers.Exist
        (D.Header, Messages.Sec_WebSocket_Key1_Token)
      then
         D.Content_Length := 8;
      end if;

      --  The Transfer-Encoding header overrides the Content-Length header
      --  (RFC 9112 6.3).

      if AWS.Headers.Exist (D.Header, Messages.Transfer_Encoding_Token) then
         D.Content_Length := 0;
      end if;

      D.SOAP_Action := AWS.Headers.Exist (D.Header, Messages.SOAPAction_Token);

      declare
         use AWS.Headers;

         Cookies_Set : constant VString_Array :=
                         Get_Values (D.Header, Messages.Cookie_Token);
      begin
         for Idx in Cookies_Set'Range loop
            declare
               --  The expected Cookie line is:
               --  Cookie: ... AWS=<cookieID>[,;] AWS_Private=<key>[,;] ...

               use type AWS.Session.Id;

               procedure Value
                 (Item : String;
                  Quit : in out Boolean) is null;
               --  Called for every un-named value read from the header value

               procedure Named_Value
                 (Name  : String;
                  Value : String;
                  Quit  : in out Boolean);
               --  Called for every named value read from the header value

               SID_Found   : Boolean := False;
               P_SID_Found : Boolean := False;

               -----------------
               -- Named_Value --
               -----------------

               procedure Named_Value
                 (Name  : String;
                  Value : String;
                  Quit  : in out Boolean) is
               begin
                  --  Check if it is current process Cookie

                  if Name = AWS_Session_Name then
                     D.Session_Id := AWS.Session.Value (Value);

                     --  Check if the cookie value was correct

                     if D.Session_Id = AWS.Session.No_Session then
                        return;
                     end if;

                     --  Check if cookie exists in the server

                     if not AWS.Session.Exist (D.Session_Id) then
                        --  Reset to empty cookie if session does not exist.
                        --  This is a case where a session has timed out.

                        D.Session_Id        := AWS.Session.No_Session;
                        D.Session_Private   := No_Session_Private;
                        D.Session_Timed_Out := True;

                        return;
                     end if;

                     --  Check if the session has expired, even though it
                     --  hasn't been deleted yet by the cleaner task.

                     if AWS.Session.Has_Expired (D.Session_Id) then
                        AWS.Session.Delete (D.Session_Id);
                        D.Session_Id        := AWS.Session.No_Session;
                        D.Session_Private   := No_Session_Private;
                        D.Session_Timed_Out := True;
                        return;
                     end if;

                     SID_Found := True;

                  elsif Name = AWS_Session_Priv_Name then
                     if Value'Length = D.Session_Private'Length then
                        D.Session_Private := Value;
                        P_SID_Found := True;
                     end if;
                  end if;

                  Quit := SID_Found and then P_SID_Found;
               end Named_Value;

               -----------
               -- Parse --
               -----------

               procedure Parse is
                 new AWS.Headers.Values.Parse (Value, Named_Value);

            begin
               Parse (To_String (Cookies_Set (Idx)));

               --  Exit when we have found the session cookies

               exit when D.Session_Id /= AWS.Session.No_Session
                 and then D.Session_Private /= No_Session_Private;
            end;
         end loop;

         --  The protocol names of the Upgrade header list are
         --  case-insensitive. The upgrade is validated by the server.

         if AWS.Headers.Values.Unnamed_Value_Exists
              (AWS.Headers.Get_Values (D.Header, Messages.Upgrade_Token),
               Messages.H2C_Token,
               Case_Sensitive => False)
         then
            D.Protocol := Upgrade_To_H2C;
         end if;

         --  Now double check that the session id is valid and has not been
         --  compromised.

         if D.Session_Private /= Create_Private_Hash (SID => D.Session_Id) then
            --  There is mismatch, could be a corrupted session id
            D.Session_Id := AWS.Session.No_Session;
         end if;
      end;
   end Update_Data_From_Header;

   --------------
   -- Uploaded --
   --------------

   procedure Uploaded (D : in out Data) is
   begin
      D.Uploaded := True;
   end Uploaded;

end AWS.Status.Set;
