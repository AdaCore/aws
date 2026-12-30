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

--  This procedure is responsible of handling the HTTP protocol. Every
--  responses and incoming requests are parsed/formated here.

with Ada.Characters.Handling;
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Real_Time;
with Ada.Streams;
with Ada.Strings.Unbounded;

with AWS.Attachments;
with AWS.Headers.Values;
with AWS.Log;
with AWS.Messages;
with AWS.MIME;
with AWS.Net.Buffered;
with AWS.Net.Std;
with AWS.Parameters;
with AWS.Resources.Streams.Memory;
with AWS.Response.Set;
with AWS.Server.Context;
with AWS.Server.HTTP_Utils;
with AWS.Server.Status;
with AWS.Status.Set;
with AWS.Translator;
with AWS.Utils;

with AWS.HTTP2.Connection;
with AWS.HTTP2.Frame.Data;
with AWS.HTTP2.Frame.GoAway;
with AWS.HTTP2.Frame.List;
with AWS.HTTP2.Frame.RST_Stream;
with AWS.HTTP2.Frame.Settings;
with AWS.HTTP2.Message.List;
with AWS.HTTP2.Stream.Set;

separate (AWS.Server)

--  Some implementation notes:
--
--  3.3 - in TLS mode both client & server must send a connection preface
--

procedure Protocol_Handler_V2
  (LA            : in out Line_Attribute_Record;
   Will_Close    : out Boolean;
   HTTP2_Ref     : HTTP2_Context_References.Ref;
   Check_Preface : Boolean := True)
is
   use Ada.Streams;

   use AWS.Server.HTTP_Utils;

   use type AWS.Status.Protocol_State;
   use type HTTP2.Stream_Id;
   use type HTTP2.Stream.Upload_State_Kind;

   use all type HTTP2.Frame.Kind_Type;

   procedure Handle_HTTP2_Settings;
   --  This handles the HTTP2-Settings header when doing an upgrade from HTTP/1
   --  to HTTP/2. The header name is HTTP2-Settings and the value is a base64
   --  encoded of a settings frame payload.

   procedure Handle_Control_Frame
     (Frame : HTTP2.Frame.Object'Class; Error : out HTTP2.Error_Codes)
     with Pre => Frame.Stream_Id = 0;
   --  Handle a control frame (Frame id = 0)

   Malformed_Request : exception;
   --  Raised when a request is malformed, this is a stream error (RFC 7540
   --  8.1.2.6).

   procedure Handle_Message (Stream : in out HTTP2.Stream.Object);
   --  Handle the request on Stream, raises Malformed_Request if the request
   --  is malformed.

   function Handle_Message
     (Stream       : HTTP2.Stream.Object;
      Upload_Error : String := "";
      Error_Code   : Messages.Status_Code := Messages.S413)
      return AWS.HTTP2.Message.Object;
   --  Create the response for the request on Stream. If Upload_Error is not
   --  empty, a response with Error_Code is created with this message without
   --  calling the user's callback. For example the upload size limit has
   --  been exceeded while storing the body (413).

   procedure Handle_Body (Stream : in out HTTP2.Stream.Object);

   procedure Queue_Settings_Frame;
   --  Queue server settings frame (default configuration)

   function Create_H2_Reference return H2CR.Ref;

   function Create_HTTP2_Context return Context.Object;

   function Create_Stream (Id : HTTP2.Stream_Id) return HTTP2.Stream.Object;
   --  Create a new stream with the initial flow-control windows from the
   --  client settings for the data sent and from the server settings for
   --  the data received (RFC 7540 6.9.2).

   Case_Sensitive_Parameters : constant Boolean :=
                                 CNF.Case_Sensitive_Parameters
                                   (LA.Server.Properties);

   Extended_Log     : constant Boolean :=
                        CNF.Log_Extended_Fields_Length
                          (LA.Server.Properties) > 0;

   Keep_Alive_Close_Limit : constant Natural :=
                              CNF.Keep_Alive_Close_Limit
                                (LA.Server.Properties);

   Sock             : constant Socket_Access :=
                        LA.Server.Slots.Get_Socket (Index => LA.Line);

   Free_Slots : Natural;

   Deferred_Messages : HTTP2.Message.List.Object;
   --  Deferreed messages waiting to be sent when the flow control window will
   --  allow.

   Answers    : HTTP2.Frame.List.Object;
   --  Set of frames to be sent

   Error_Answer : Response.Data;
   Request      : AWS.Status.Data renames LA.Stat.all;

   procedure Finalize;
   --  Free resources on return from Protocol_Handler_V2

   function Has_Pending_Data return Boolean;
   --  Returns True if a DATA frame is waiting to be sent in Answers

   procedure Linger;
   --  To be called when the connection is about to be closed by the server and
   --  after the last frame has been sent. Closes the sending side and discards
   --  what the client is still sending until it closes the connection, for a
   --  limited time.
   --
   --  The client can send frames until it has received the last answer and
   --  the GOAWAY frame, for example the WINDOW_UPDATE frames for the DATA
   --  received (RFC 7540 6.9). If the socket is closed at this point the
   --  connection is reset and the client can lose the end of the answer or the
   --  GOAWAY frame, which must be received for the connection to be terminated
   --  gracefully (RFC 7540 9.1).

   procedure Process_Error (E : Exception_Occurrence);
   --  Call LA.Server.Exception_Handler and Log_Commit in last exception
   --  handlers.

   Finalizer : AWS.Utils.Finalizer (Finalize'Access) with Unreferenced;
   S         : HTTP2.Stream.Set.Object;

   -------------------------
   -- Create_H2_Reference --
   -------------------------

   function Create_H2_Reference return H2CR.Ref is
   begin
      if HTTP2_Ref.Is_Null then
         return Result : H2CR.Ref do
            Result.Set (HTTP2_Context'(others => <>));
         end return;

      else
         return HTTP2_Ref;
      end if;
   end Create_H2_Reference;

   H2_Ref : constant H2CR.Ref := Create_H2_Reference;

   Last_SID : HTTP2.Stream.Id renames H2_Ref.Unchecked_Get.Last_Stream_Id;
   --  Highest stream id opened by the client and that might have been
   --  processed. It is sent in GOAWAY frames (RFC 7540 6.8), including when
   --  the connection is terminated on an exception. It is kept in the
   --  connection context as the stream ids must be increasing on the whole
   --  connection (RFC 7540 5.1.1).

   --------------------------
   -- Create_HTTP2_Context --
   --------------------------

   function Create_HTTP2_Context return Context.Object is
      Ref : constant H2CR.Element_Access := H2_Ref.Unchecked_Get;
   begin
      return (LA.Server, LA.Line, Ref.Tab_Enc'Access, Ref.Tab_Dec'Access,
              Ref.Settings'Access);
   end Create_HTTP2_Context;

   Ctx : constant Context.Object := Create_HTTP2_Context;

   -------------------
   -- Create_Stream --
   -------------------

   function Create_Stream (Id : HTTP2.Stream_Id) return HTTP2.Stream.Object is
   begin
      return HTTP2.Stream.Create
        (Sock, Id,
         Window_Size         =>
           Ctx.Settings.Initial_Window_Size (HTTP2.Connection.Peer),
         Receive_Window_Size =>
           Ctx.Settings.Initial_Window_Size (HTTP2.Connection.Local));
   end Create_Stream;

   --------------
   -- Finalize --
   --------------

   procedure Finalize is
   begin
      AWS.Status.Set.Free (Request);

      for T of S loop
         AWS.Status.Set.Free (T.Status.all);
      end loop;
   end Finalize;

   -----------------
   -- Handle_Body --
   -----------------

   procedure Handle_Body (Stream : in out HTTP2.Stream.Object) is

      Status : AWS.Status.Data renames Stream.Status.all;

      procedure Handle_POST;
      --  Process POST message and handle possible parameters and attachments

      -----------------
      -- Handle_POST --
      -----------------

      procedure Handle_POST is
         use Ada.Strings.Unbounded;

         procedure Named_Value
           (Name, Value : String; Quit : in out Boolean);
         --  Looking for the Boundary value in the  Content-Type header line

         procedure Value (Item : String; Quit : in out Boolean);
         --  Reading the first unnamed value into the Status_Content_Type
         --  variable from the Content-Type header line.

         function Get_Line return String;
         --  Read a line from Sock

         procedure Read (Buffer : out Stream_Element_Array);
         --  Fill buffer from Sock

         procedure Read_Body
           (Stat : in out AWS.Status.Data; Boundary : String);
         --  Read Sock until Boundary is found

         procedure Check_Data_Timeout;
         --  Check data time-out using server settings

         Status_Multipart_Boundary : Unbounded_String;
         Status_Root_Part_CID      : Unbounded_String;
         Status_Content_Type       : Unbounded_String;

         R_Body : constant not null access
                    Resources.Streams.Memory.Stream_Type'Class :=
                      AWS.Status.Binary_Data (Stream.Status.all);

         ------------------------
         -- Check_Data_Timeout --
         ------------------------

         procedure Check_Data_Timeout is
         begin
            null;
         end Check_Data_Timeout;

         --------------
         -- Get_Line --
         --------------

         function Get_Line return String is
         begin
            return R_Body.Get_Line;
         end Get_Line;

         -----------------
         -- Named_Value --
         -----------------

         procedure Named_Value
           (Name, Value : String; Quit : in out Boolean)
         is
            pragma Unreferenced (Quit);
            L_Name : constant String := Characters.Handling.To_Lower (Name);
         begin
            if L_Name = "boundary" then
               Status_Multipart_Boundary := To_Unbounded_String (Value);
            elsif L_Name = "start" then
               Status_Root_Part_CID := To_Unbounded_String (Value);
            end if;
         end Named_Value;

         ----------
         -- Read --
         ----------

         procedure Read (Buffer : out Stream_Element_Array) is
            Last : Stream_Element_Offset;
         begin
            R_Body.Read (Buffer, Last);
         end Read;

         ---------------
         -- Read_Body --
         ---------------

         procedure Read_Body
           (Stat     : in out AWS.Status.Data;
            Boundary : String)
         is
            pragma Unreferenced (Stat);
            Look_For : constant Stream_Element_Array :=
                         Translator.To_Stream_Element_Array (Boundary);
            Pos      : Stream_Element_Offset := Look_For'First;
            Buf      : Stream_Element_Array (1 .. 1);
         begin
            loop
               Read (Buf);

               if Buf (Buf'First) = Look_For (Pos) then
                  exit when Pos = Look_For'Last;
                  Pos := Pos + 1;
               else
                  Pos := Look_For'First;
               end if;
            end loop;
         end Read_Body;

         -----------------------
         -- Multipart_Message --
         -----------------------

         package Multipart_Message is new Multipart_Message_G
            (True, LA.Server.Properties,
             Get_Line, Read, Read_Body, Check_Data_Timeout);

         -----------
         -- Value --
         -----------

         procedure Value (Item : String; Quit : in out Boolean) is
         begin
            if Status_Content_Type /= Null_Unbounded_String then
               --  Only first unnamed value is the Content_Type

               Quit := True;

            elsif Item'Length > 0 then
               Status_Content_Type := To_Unbounded_String (Item);
            end if;
         end Value;

         procedure Parse is new AWS.Headers.Values.Parse (Value, Named_Value);

         S  : constant not null access AWS.Status.Data := Stream.Status;
         CT : constant String := AWS.Status.Content_Type (S.all);

         Attachments : AWS.Attachments.List;

      begin
         --  Parse Content-Type to get the multipart information

         Parse (CT);

         R_Body.Reset;

         --  The media type is compared, the Content-Type header can have
         --  parameters, for example the charset.

         if Status_Content_Type = MIME.Application_Form_Data then
            AWS.Status.Set.Parameters_From_Body (S.all);

         elsif Status_Content_Type = MIME.Multipart_Form_Data then
            --  This is a file upload

            Multipart_Message.File_Upload
              (S.all,
               Attachments,
               "--" & To_String (Status_Multipart_Boundary),
               "--" & To_String (Status_Multipart_Boundary) & "--",
               True);

         elsif Status_Content_Type = MIME.Multipart_Related then
            --  Attachments are to be written to separate files

            Multipart_Message.Store_Attachments
              (S.all,
               Attachments,
               "--" & To_String (Status_Multipart_Boundary),
               "--" & To_String (Status_Multipart_Boundary) & "--",
               True,
               To_String (Status_Multipart_Boundary),
               To_String (Status_Root_Part_CID));
         end if;

         --  The attachments, if any, have been recorded into the request
         --  status by the multipart message handling.

         AWS.Status.Reset_Body_Index (S.all);

         AWS.Status.Set.Uploaded (S.all);
      end Handle_POST;

      use type AWS.Status.Request_Method;

   begin
      Stream.Append_Body (Status);

      --  With HTTP/2 the whole body is always uploaded when receiving frames

      AWS.Status.Set.Uploaded (Status);

      if AWS.Status.Method (Status) = AWS.Status.POST
        and then AWS.Status.Binary_Size (Status) > 0
      then
         Handle_POST;
      end if;
   end Handle_Body;

   --------------------------
   -- Handle_Control_Frame --
   --------------------------

   procedure Handle_Control_Frame
     (Frame : HTTP2.Frame.Object'Class;
      Error : out HTTP2.Error_Codes)
   is
      Add_FC  : Integer;
      Streams : HTTP2.Stream.Set.Object renames S;
   begin
      Ctx.Settings.Handle_Control_Frame (Frame, Answers, Add_FC, Error);

      --  The change of the initial window size applies to the streams, a
      --  window exceeding the maximum is a connection error (RFC 7540
      --  6.9.2).

      if Add_FC /= 0 then
         for S of Streams loop
            if S.Is_Released then
               null;

            elsif HTTP2.Connection.Flow_Control_Window_Valid
                    (S.Flow_Control_Window, Add_FC)
            then
               S.Update_Flow_Control_Window (Add_FC);

            else
               Error := HTTP2.C_Flow_Control_Error;
            end if;
         end loop;
      end if;
   end Handle_Control_Frame;

   ---------------------------
   -- Handle_HTTP2_Settings --
   ---------------------------

   procedure Handle_HTTP2_Settings is
      HTTP2_Settings   : constant String :=
                           AWS.Headers.Get_Values
                             (AWS.Status.Header (Request),
                              Messages.HTTP2_Settings);
      Settings_Payload : constant Stream_Element_Array :=
                           Translator.Base64_Decode (HTTP2_Settings);
      Frame            : constant HTTP2.Frame.Settings.Object :=
                           HTTP2.Frame.Settings.Create (Settings_Payload);
   begin
      Ctx.Settings.Set (Frame.Values);
   end Handle_HTTP2_Settings;

   --------------------
   -- Handle_Message --
   --------------------

   function Handle_Message
     (Stream       : HTTP2.Stream.Object;
      Upload_Error : String := "";
      Error_Code   : Messages.Status_Code := Messages.S413)
      return AWS.HTTP2.Message.Object
   is
      Status : AWS.Status.Data renames Stream.Status.all;
   begin
      if Extended_Log then
         AWS.Log.Set_Field
           (LA.Server.Log, LA.Log_Data,
            "c-ip", Net.Peer_Addr (Sock.all));

         AWS.Log.Set_Field
           (LA.Server.Log, LA.Log_Data,
            "c-port", Utils.Image (Net.Peer_Port (Sock.all)));

         AWS.Log.Set_Field
           (LA.Server.Log, LA.Log_Data,
            "s-ip", Net.Get_Addr (Sock.all));

         AWS.Log.Set_Field
           (LA.Server.Log, LA.Log_Data,
            "s-port", Utils.Image (Net.Get_Port (Sock.all)));
      end if;

      --  If there is no more slot available and we have many
      --  of them, try to abort one of them.

      LA.Server.Slots.Increment_Slot_Activity_Counter (LA.Line, Free_Slots);

      if Extended_Log then
         AWS.Log.Set_Field
           (LA.Server.Log, LA.Log_Data,
            "s-free-slots", Utils.Image (Free_Slots));
      end if;

      declare
         No_Length : constant Boolean :=
                       Stream.Content_Length = HTTP2.Stream.Undefined_Length;

         --  If the upload size limit is exceeded for a SOAP request, build an
         --  appropriate error response. In standard HTTP request the body can
         --  be downloaded on the callabck if needed and validated by the user
         --  which is not possible during a SOAP request.
         --
         --  If there is no content-length, the upload size limit has been
         --  exceeded while receiving the body which has been dropped, so an
         --  error response is sent for both SOAP and standard requests (as
         --  done for chunked encoding in HTTP/1).

         R : Response.Data :=
               (if Upload_Error /= ""
                then Response.Build
                       (Status_Code  => Error_Code,
                        Content_Type => MIME.Text_Plain,
                        Message_Body => Upload_Error)
                elsif Stream.Upload_State = HTTP2.Stream.Upload_Oversize
                  and then (AWS.Status.Is_SOAP (Status) or else No_Length)
                then Response.Build
                       (Status_Code  => Messages.S413,
                        Content_Type => MIME.Text_Plain,
                        Message_Body =>
                          "Server upload size limit exceeded, "
                          & (if No_Length
                             then "bytes received :"
                                  & Stream.Bytes_Received'Image
                             else "Content-Length :"
                                  & Stream.Content_Length'Image))
                else Server.HTTP_Utils.Build_Answer (LA.Server.all, Status));

         procedure Add_Header (Name, Value : String) with Inline;
         --  Add header into response R

         -----------------
         --  Add_Header --
         -----------------

         procedure Add_Header (Name, Value : String) is
         begin
            Response.Set.Add_Header
              (R, Characters.Handling.To_Lower (Name), Value);
         end Add_Header;

      begin
         if Stream.Upload_State = HTTP2.Stream.Upload_Oversize
           and then Response.Is_Continue (R)
         then
            return HTTP2.Message.Undefined;
         end if;

         --  The general headers

         Add_Header
           (Messages.Date_Token,
            Messages.To_HTTP_Date (Utils.GMT_Clock));

         if AWS.Response.Content_Type (R) /= "" then
            Add_Header
              (Messages.Content_Type_Token,
               AWS.Response.Content_Type (R));
         end if;

         declare
            Server : constant String :=
                       CNF.Server_Header (LA.Server.Properties);
         begin
            if Server /= "" then
               Add_Header (Messages.Server_Token, Server);
            end if;
         end;

         if CNF.Session (LA.Server.Properties)
           and then AWS.Status.Session_Created (Status)
         then
            --  This is an HTTP connection with session but there is no session
            --  ID set yet. So, send cookie to client browser.

            Add_Header
              (Messages.Set_Cookie_Token,
               CNF.Session_Name (LA.Server.Properties) & '='
               & Session.Image (AWS.Status.Session (Status))
               & "; path=/; Version=1");

            --  And the internal private session

            Add_Header
              (Messages.Set_Cookie_Token,
               CNF.Session_Private_Name (LA.Server.Properties) & '='
               & AWS.Status.Session_Private (Status)
               & "; path=/; Version=1");
         end if;

         return O : constant HTTP2.Message.Object :=
           HTTP2.Message.Create (R, Status, Stream.Identifier)
         do
            Stream.Response.all := R;
            AWS.Status.Set.Free (Status);
         end return;
      end;
   end Handle_Message;

   --------------------
   -- Handle_Message --
   --------------------

   procedure Handle_Message (Stream : in out HTTP2.Stream.Object) is

      use type HTTP2.Error_Codes;

      procedure Validate_Headers
        (Headers : AWS.Headers.List;
         Error   : out HTTP2.Error_Codes);
      --  Validate headers name as required by HTTP/2

      ----------------------
      -- Validate_Headers --
      ----------------------

      procedure Validate_Headers
        (Headers : AWS.Headers.List;
         Error   : out HTTP2.Error_Codes)
      is
         Header_Found : Boolean := False;

         type Pseudo_Enum is (Method, Scheme, Path, Authority);
         --  The request pseudo headers, at most one of each (RFC 7540
         --  8.1.2.3).

         subtype Mandatory_Pseudo is Pseudo_Enum range Method .. Path;
         --  The pseudo headers which must be present

         Has_Pseudo : array (Pseudo_Enum) of Boolean := [others => False];

         procedure Log_Error (Message : String);
         --  Writes message to the error log and set Error to C_Protocol_Error

         function Valid_Name (Name : String) return Boolean is
           (Name'Length > 0
            and then (for all K in Name'Range =>
                        Name (K) in '!' .. '@' | '[' .. '~'
                        and then (Name (K) /= ':' or else K = Name'First)));
         --  A field name must not contain the characters 16#00#-16#20#,
         --  16#41#-16#5A# (upper case) and 16#7F#-16#FF#, a colon is only
         --  allowed as the first character of a pseudo header (RFC 7540
         --  8.1.2 and RFC 9113 8.2.1).

         function Valid_Value (Value : String) return Boolean is
           ((for all C of Value => C not in ASCII.NUL | ASCII.CR | ASCII.LF)
            and then (Value'Length = 0
                      or else (Value (Value'First) not in ' ' | ASCII.HT
                               and then Value (Value'Last)
                                          not in ' ' | ASCII.HT)));
         --  A field value must not contain NUL, CR or LF characters (RFC
         --  7540 10.3) nor start or end with a white space (RFC 9113 8.2.1)

         ---------------
         -- Log_Error --
         ---------------

         procedure Log_Error (Message : String) is
         begin
            AWS.Log.Write
              (LA.Server.Error_Log, Stream.Status.all, Message);
            Error := HTTP2.C_Protocol_Error;
         end Log_Error;

      begin
         Error := HTTP2.C_No_Error;

         for K in 1 .. Headers.Count loop
            declare
               Header : constant String := Headers.Get_Name (K);
               Value  : constant String := Headers.Get_Value (K);
            begin
               if HTTP2.Debug then
                  Text_IO.Put_Line ("#hg " & Header & ' ' & Value);
               end if;

               if Header'Length > 1 and then Header (Header'First) = ':' then
                  --  Pseudo header

                  if Header_Found then
                     Log_Error ("pseudo headers must appear first");
                     return;
                  end if;

                  if Header in Messages.Method_Token | Messages.Scheme_Token
                             | Messages.Path2_Token | ":authority"
                  then
                     declare
                        PH : constant Pseudo_Enum :=
                               Pseudo_Enum'Value
                                 (Header (Header'First + 1 .. Header'Last));
                     begin
                        if Has_Pseudo (PH) then
                           Log_Error
                             ("duplicate " & Header & " pseudo header");
                           return;
                        end if;

                        Has_Pseudo (PH) := True;

                        if PH = Path and then Value = "" then
                           Log_Error ("empty header path should be rejected");
                           return;
                        end if;
                     end;

                  else
                     Log_Error ("unknown pseudo header " & Header);
                     return;
                  end if;

               else
                  Header_Found := True;
               end if;

               if not Valid_Name (Header) then
                  Log_Error ("invalid header name " & Header);
                  return;

               elsif not Valid_Value (Value) then
                  Log_Error ("invalid value for header " & Header);
                  return;

               elsif Header in "connection" | "keep-alive" | "proxy-connection"
                             | "transfer-encoding" | "upgrade"
               then
                  --  The connection specific headers are not allowed (RFC
                  --  7540 8.1.2.2 and RFC 9113 8.2.2).

                  Log_Error ("no connection specific header allowed");
                  return;

               elsif Header = "te" and then Value /= "trailers" then
                  Log_Error
                    ("no TE header except with single value ""trailers""");
                  return;
               end if;
            end;
         end loop;

         --  Check if mandatory pseudo headers are present

         for PH in Mandatory_Pseudo loop
            if not Has_Pseudo (PH) then
               Log_Error
                 ("pseudo header :"
                  & Ada.Characters.Handling.To_Lower (PH'Img)
                  & " must exists");
               return;
            end if;
         end loop;

         --  The path must be an absolute path, or "*" for an OPTIONS
         --  request (RFC 7540 8.1.2.3).

         declare
            Path   : constant String := Headers.Get (Messages.Path2_Token);
            Method : constant String := Headers.Get (Messages.Method_Token);
         begin
            if Path (Path'First) /= '/'
              and then (Path /= "*" or else Method /= "OPTIONS")
            then
               Log_Error ("invalid :path " & Path);
            end if;
         end;
      end Validate_Headers;

      Headers  : constant AWS.Headers.List := Stream.Headers;
      Oversize : constant Boolean :=
                   Stream.Upload_State = HTTP2.Stream.Upload_Oversize;
      Status   : AWS.Status.Data renames Stream.Status.all;
      Error    : HTTP2.Error_Codes;

   begin
      AWS.Status.Set.Reset (Status);

      AWS.Status.Set.Case_Sensitive_Parameters
        (Status, Case_Sensitive_Parameters);

      AWS.Status.Set.Headers (Status, Headers);

      --  Check headers' validity

      Validate_Headers (Headers, Error);

      if Error /= HTTP2.C_No_Error then
         raise Malformed_Request with "headers validity check fails";

      elsif Stream.Has_Invalid_Content_Length then
         raise Malformed_Request with "invalid content-length";
      end if;

      --  The authority of the target URI is given by the :authority pseudo
      --  header, the Host header is usually not present. It is provided as
      --  the Host header if not present, otherwise both must be the same
      --  (RFC 7540 8.1.2.3 and RFC 9113 8.3.1).

      declare
         use Ada.Characters.Handling;

         Authority : constant String := Headers.Get (":authority");
      begin
         if Authority /= "" then
            if not Headers.Exist (Messages.Host_Token) then
               declare
                  With_Host : AWS.Headers.List := Headers;
               begin
                  With_Host.Add (To_Lower (Messages.Host_Token), Authority);
                  AWS.Status.Set.Headers (Status, With_Host);
               end;

            elsif To_Lower (Headers.Get (Messages.Host_Token))
              /= To_Lower (Authority)
            then
               raise Malformed_Request with "Host and :authority differ";
            end if;
         end if;
      end;

      AWS.Status.Set.Update_Data_From_Header (Status);

      --  And set the request information

      declare
         Path        : constant String := Headers.Get (Messages.Path2_Token);
         Path_Last   : Positive;
         Query_First : Positive;

      begin
         HTTP_Utils.Split_Path (Path, Path_Last, Query_First);

         AWS.Status.Set.Request
           (Status,
            Method       => Headers.Get (Messages.Method_Token),
            URI          => Path (Path'First .. Path_Last),
            HTTP_Version => HTTP_2,
            Target       => Path);

         AWS.Status.Set.Query
           (Status,
            Parameters => Path (Query_First .. Path'Last));
      end;

      --  Set status socket and peername

      AWS.Status.Set.Socket (Status, Sock);

      AWS.Status.Set.Connection_Data
        (Status,
         CNF.Server_Host (LA.Server.Properties),
         AWS.Server.Status.Port (LA.Server.all),
         CNF.Security (LA.Server.Properties));

      Will_Close :=
        HTTP_Acceptors.Length (LA.Server.Acceptor) >= Keep_Alive_Close_Limit;

      AWS.Status.Set.Keep_Alive (Status, not Will_Close);

      declare
         use Ada.Strings.Unbounded;
         Upload_Error : Unbounded_String;
      begin
         if not Oversize then
            begin
               Handle_Body (Stream);
            exception
               when E : Upload_Size_Limit_Error =>
                  --  The upload size limit has been exceeded while storing
                  --  the body, for example on the decoded size of a gzip
                  --  body. Only this request is answered with an error, the
                  --  whole request has been received so the connection and
                  --  the other streams are not concerned.

                  Upload_Error := To_Unbounded_String (Exception_Message (E));
            end;
         end if;

         --  Set back the status caller

         LA.Stat := Stream.Status;

         declare
            M : constant HTTP2.Message.Object :=
                  Handle_Message (Stream, To_String (Upload_Error));
         begin
            if Oversize then
               Stream.Upload_Decision (Allow => not M.Is_Defined);
            end if;

            if M.Is_Defined then
               Deferred_Messages.Append (M);
            end if;
         end;
      end;
   end Handle_Message;

   ----------------------
   -- Has_Pending_Data --
   ----------------------

   function Has_Pending_Data return Boolean is
   begin
      for F of Answers loop
         if F.Kind = K_Data then
            return True;
         end if;
      end loop;

      return False;
   end Has_Pending_Data;

   ------------
   -- Linger --
   ------------

   procedure Linger is
      use Ada.Real_Time;

      Max_Time : constant Time_Span := Seconds (2);
      --  The maximum time the line is kept for a client not closing the
      --  connection.

      Deadline : constant Time := Clock + Max_Time;
      Buffer   : Stream_Element_Array (1 .. 4_096);
      Last     : Stream_Element_Offset;
      Left     : Duration;
   begin
      --  On a secure connection this also sends the TLS close_notify alert
      --  (RFC 8446 6.1).

      Sock.Shutdown (Net.Shut_Write);

      loop
         Left := To_Duration (Deadline - Clock);

         exit when Left <= 0.0
           or else not Sock.Poll
                         ([Net.Input => True, Net.Output => False], Left)
                           (Net.Input);

         --  The data are discarded, so they are read from the plain socket
         --  even on a secure connection: there is no need to decrypt them and
         --  an incomplete TLS record cannot block the line. Socket_Error is
         --  raised when the connection is closed by the client.

         Net.Std.Receive (Net.Std.Socket_Type (Sock.all), Buffer, Last);
      end loop;

   exception
      when Net.Socket_Error =>
         null;
   end Linger;

   -------------------
   -- Process_Error --
   -------------------

   procedure Process_Error (E : Exception_Occurrence) is
   begin
      LA.Server.Exception_Handler
        (E,
         LA.Server.Error_Log,
         AWS.Exceptions.Data'(False, LA.Line, LA.Stat.all),
         Error_Answer);

      Log_Commit
        (Ctx.HTTP.all, Error_Answer, LA.Stat.all,
         Response.Content_Length (Error_Answer));
   end Process_Error;

   --------------------------
   -- Queue_Settings_Frame --
   --------------------------

   procedure Queue_Settings_Frame is
      use HTTP2.Frame.Settings;
   begin
      Create (To_Set (LA.Server.Properties)).Send (Sock.all);
   end Queue_Settings_Frame;

begin
   Will_Close := False;

   --  Initialize the HPACK tables to encode/decode headers

   LA.Log_Data := AWS.Log.Empty_Fields_Table;

   --  The first bytes on the connection should be a connection preface

   if Check_Preface then
      declare
         Preface : Stream_Element_Array
                     (HTTP2.Client_Connection_Preface'Range);
      begin
         Net.Buffered.Read (Sock.all, Preface);

         if Preface /= HTTP2.Client_Connection_Preface then
            HTTP2.Frame.GoAway.Create
              (Stream_Id => 0,
               Error     => HTTP2.C_Protocol_Error).Send (Sock.all);

            raise HTTP2.Protocol_Error
              with HTTP2.Exception_Message
                     (HTTP2.C_Protocol_Error, "wrong connection preface");
         end if;
      end;
   end if;

   if HTTP2_Ref.Is_Null then
      Ctx.Settings.Set (LA.Server.Properties);

      --  Handle the settings frame now. There is two cases:
      --  1. When upgrading from HTTP/1 (h2c) handle HTTP2-Settings payload
      --     (a setting frame).
      --  2. Read the first frame which should be the settings frame if using
      --     h2.

      if AWS.Status.Protocol (Request) = AWS.Status.H2C then
         Handle_HTTP2_Settings;

      else
         --  First frame should be a setting frame

         Ctx.Settings.Set (Sock.all);
      end if;

      --  Now send AWS settings frame, it must be the first frame sent by the
      --  server (RFC 7540 3.5).

      Queue_Settings_Frame;

      --  Acknowledge the client settings frame (RFC 7540 6.5.3). When
      --  upgrading from HTTP/1 the settings are sent in the HTTP2-Settings
      --  header, the 101 response is then the acknowledgment (RFC 7540
      --  3.2.1).

      if AWS.Status.Protocol (Request) /= AWS.Status.H2C then
         HTTP2.Frame.Settings.Ack.Send (Sock.all);
      end if;
   end if;

   --  The maximum number of simultaneous stream has now been negociated

   declare
      use HTTP2;
      use type Containers.Count_Type;
      use type HTTP2.Stream.State_Kind;

      Max_Stream    : constant Containers.Count_Type :=
                        Containers.Count_Type
                          (Ctx.Settings.Max_Concurrent_Streams
                             (HTTP2.Connection.Local));
      --  The number of streams the client can open is limited by the server
      --  settings (RFC 7540 5.1.2 and 6.5.2).

      Header_Block  : HTTP2.Stream_Id := 0;
      --  The stream of the header block being received, if not 0 the next
      --  frame must be a CONTINUATION frame for this stream (RFC 7540 6.2
      --  and 6.10).

      package Id_Lists is
        new Ada.Containers.Doubly_Linked_Lists (HTTP2.Stream_Id);

      Max_Closed : constant := 128;
      --  Number of the most recently closed streams kept. Frames can still be
      --  received on a closed stream, they are handled depending on the way
      --  the stream has been closed (RFC 7540 5.1), for example they are
      --  ignored if the server has reset the stream. A frame received on an
      --  older closed stream is handled as received on a stream not used.

      Closed_Ids : Id_Lists.List;
      --  The closed streams kept in S, the oldest first

      function Active_Streams return Containers.Count_Type is
        (S.Length - Closed_Ids.Length);
      --  The number of streams opened, not closed or whose answer is not
      --  sent. Streams in the open or half-closed states count toward the
      --  maximum number of concurrent streams (RFC 7540 5.1.2).

      function Has_Pending (Id : HTTP2.Stream_Id) return Boolean;
      --  Returns True if a message or frames are waiting to be sent on stream
      --  Id.

      procedure Cancel (Id : HTTP2.Stream_Id);
      --  Remove the message and the frames waiting to be sent on stream Id

      procedure Check_Closed (Id : HTTP2.Stream_Id);
      --  If the stream Id is closed and has nothing more to send, its
      --  resources are released and it is kept as closed. The oldest closed
      --  stream is then removed if needed.

      procedure Reset_Stream (Id : HTTP2.Stream_Id; Error : Error_Codes);
      --  A stream error, the stream is reset with the given error code and
      --  the answer being sent, if any, is dropped (RFC 7540 5.4.2).

      procedure Handle_Request (Id : HTTP2.Stream_Id);
      --  Handle the request on stream Id, a malformed request is a stream
      --  error (RFC 7540 8.1.2.6).

      Peer_GoAway : Boolean := False;
      --  Set when a GOAWAY frame has been received from the client

      Data_Sent : Boolean := False;
      --  Set when a DATA frame has been sent while sending the answers

      ------------
      -- Cancel --
      ------------

      procedure Cancel (Id : HTTP2.Stream_Id) is
         use HTTP2.Message.List.List;
         C, N : Cursor := Deferred_Messages.First;
      begin
         while Has_Element (C) loop
            N := Next (C);

            if Element (C).Stream_Id = Id then
               Deferred_Messages.Delete (C);
            end if;

            C := N;
         end loop;

         for K in reverse Answers.First_Index .. Answers.Last_Index loop
            if Answers (K).Stream_Id = Id then
               Answers.Delete (K);
            end if;
         end loop;
      end Cancel;

      ------------------
      -- Check_Closed --
      ------------------

      procedure Check_Closed (Id : HTTP2.Stream_Id) is
      begin
         if S.Contains (Id)
           and then S (Id).State = HTTP2.Stream.Closed
           and then not S (Id).Is_Released
           and then not Has_Pending (Id)
         then
            S (Id).Release;
            Closed_Ids.Append (Id);

            if Closed_Ids.Length > Max_Closed then
               S.Exclude (Closed_Ids.First_Element);
               Closed_Ids.Delete_First;
            end if;
         end if;
      end Check_Closed;

      --------------------
      -- Handle_Request --
      --------------------

      procedure Handle_Request (Id : HTTP2.Stream_Id) is
      begin
         Handle_Message (S (Id));
      exception
         when E : Malformed_Request =>
            AWS.Log.Write
              (LA.Server.Error_Log, S (Id).Status.all, Exception_Message (E));
            Reset_Stream (Id, C_Protocol_Error);
      end Handle_Request;

      -----------------
      -- Has_Pending --
      -----------------

      function Has_Pending (Id : HTTP2.Stream_Id) return Boolean is
      begin
         return (for some M of Deferred_Messages => M.Stream_Id = Id)
           or else (for some F of Answers => F.Stream_Id = Id);
      end Has_Pending;

      ------------------
      -- Reset_Stream --
      ------------------

      procedure Reset_Stream (Id : HTTP2.Stream_Id; Error : Error_Codes) is
      begin
         Cancel (Id);
         S (Id).Send_Frame
           (HTTP2.Frame.RST_Stream.Create (Stream_Id => Id, Error => Error));
      end Reset_Stream;

   begin
      --  We now need to answer to the request made during the upgrade

      if AWS.Status.Protocol (Request) = AWS.Status.H2C then
         S.Insert (1, Create_Stream (1));
         S (1).Set_Upgrade_Request;
         Last_SID := 1;

         --  The request status is moved to the stream, the request status
         --  must not be kept as it shares the request body with the stream
         --  status which frees it.

         S (1).Status.all := Request;

         declare
            Empty : AWS.Status.Data;
         begin
            Request := Empty;
            AWS.Status.Set.Socket (Request, Sock);
         end;

         --  The answer is sent as any other answer, following the
         --  flow-control.

         Deferred_Messages.Append (Handle_Message (S (1)));
      end if;

      For_Every_Frame : loop
         Response.Set.Mode (Error_Answer, Response.No_Data);

         --  The answers are created and sent as long as some progress is made
         --  without receiving a frame. Once the DATA frames created have been
         --  sent, the next deferred messages can be processed: the client may
         --  not send any frame until it receives the answers, waiting for a
         --  frame would then block the answers of the other streams (RFC 7540
         --  5.2 and 8.1). The DATA frames sent update the flow-control
         --  windows, nothing more is sent once they are exhausted.

         Send_Answers : loop
            Data_Sent := False;

            --  The frames of a message are only created once the DATA frames
            --  previously created have been sent. The flow-control windows are
            --  updated when the DATA frames are sent, so they are only up to
            --  date at this point and the DATA frames created will not be
            --  above them. This also avoids reading more of the message body
            --  than the windows allow. The other frames waiting to be sent,
            --  for example a PING or SETTINGS acknowledgment, are not subject
            --  to flow control (RFC 7540 6.9) and must not delay the response
            --  as no other frame may be received from the peer.

            if not Deferred_Messages.Is_Empty
              and then not Has_Pending_Data
            then
               LA.Server.Slots.Mark_Phase (LA.Line, Server_Response);

               --  All the deferred messages are processed in turn. A message
               --  whose stream has no flow-control window must not prevent the
               --  messages of the other streams from being sent: the streams
               --  on the same connection must not interfere with each other
               --  (RFC 7540 5.2). The processing is stopped once some DATA
               --  frames have been created as the flow-control windows are
               --  only updated when they are sent (see above). The messages
               --  still having frames to send are then moved at the end of the
               --  list, so that the streams are served in turn.

               declare
                  Processed    : HTTP2.Message.List.Object;
                  Data_Created : Boolean := False;
               begin
                  while not Data_Created
                    and then not Deferred_Messages.Is_Empty
                  loop
                     declare
                        M      : HTTP2.Message.Object :=
                                   Deferred_Messages.First_Element;
                        SM     : constant
                                   HTTP2.Stream.Set.Maps.Reference_Type :=
                                     S.Reference (M.Stream_Id);
                        Frames : HTTP2.Frame.List.Object;
                     begin
                        Deferred_Messages.Delete_First;

                        --  The frames are created even if there is no
                        --  flow-control window: To_Frames only creates the
                        --  DATA frames allowed by the windows, the other
                        --  frames are not subject to flow control (RFC 7540
                        --  6.9).

                        Frames := M.To_Frames (Ctx, SM);

                        for F of Frames loop
                           if F.Kind = K_Data then
                              Data_Created := True;
                           end if;
                        end loop;

                        Answers.Append (Frames);

                        --  If some more data are available, register back the
                        --  message to send corresponding remaining data
                        --  frames.

                        if M.More_Frames then
                           Processed.Append (M);

                        else
                           --  The upload has been rejected while the client is
                           --  still sending the body. Reset the stream once
                           --  the response is sent to stop the upload (RFC
                           --  7540 8.1).

                           if SM.Upload_State = HTTP2.Stream.Upload_Rejected
                             and then SM.State
                                        in HTTP2.Stream.Open
                                         | HTTP2.Stream.Half_Closed_Local
                           then
                              Answers.Append
                                (HTTP2.Frame.RST_Stream.Create
                                   (Error     => HTTP2.C_No_Error,
                                    Stream_Id => M.Stream_Id));
                           end if;

                           if not Response.Keep_Alive (SM.Response.all) then
                              Will_Close := True;
                           end if;
                        end if;
                     end;
                  end loop;

                  for M of Processed loop
                     Deferred_Messages.Append (M);
                  end loop;
               end;
            end if;

            --  Send back frames if any waiting

            while not Answers.Is_Empty
              and then Net.Buffered.Pending (Sock.all) = 0
            loop
               declare
                  Frame     : constant HTTP2.Frame.Object'Class :=
                                Answers.First_Element;
                  Stream_Id : constant HTTP2.Stream.Id := Frame.Stream_Id;
                  Stream    : HTTP2.Stream.Object_Access;
               begin
                  if Stream_Id = 0 then
                     Frame.Send (Sock.all);

                  elsif not S.Contains (Stream_Id)
                    or else S (Stream_Id).Is_Released
                  then
                     --  The stream is closed and its resources released, no
                     --  frame can be sent on it (RFC 7540 5.1).

                     null;

                  else
                     Stream := S (Stream_Id).Element;

                     if Frame.Kind = K_Data then
                        declare
                           use Ada.Strings.Unbounded;

                           Window : constant Integer :=
                                      Integer'Min
                                        (Ctx.Settings.Flow_Control_Window,
                                         S (Stream_Id).Flow_Control_Window);
                        begin
                           --  An empty DATA frame does not need any window, it
                           --  is sent even if the window is negative after a
                           --  SETTINGS frame (RFC 7540 6.9.1 and 6.9.2).

                           if Frame.Length > 0
                             and then Integer (Frame.Length) > Window
                           then
                              --  No window, wait for a WINDOW_UPDATE frame

                              exit when Window <= 0;

                              --  Only part of the DATA frame is allowed by the
                              --  window (the window can be reduced by a
                              --  SETTINGS frame after the frame creation, RFC
                              --  7540 6.9.2). Send this part and keep the
                              --  rest.

                              declare
                                 Payload : constant Stream_Element_Array :=
                                             Translator.To_Stream_Element_Array
                                               (To_String
                                                  (HTTP2.Frame.Data.Object
                                                     (Frame).Payload));
                                 Last    : constant Stream_Element_Offset :=
                                             Payload'First
                                             + Stream_Element_Offset (Window)
                                             - 1;
                                 Part    : constant HTTP2.Frame.Data.Object :=
                                             HTTP2.Frame.Data.Create
                                               (Stream_Id,
                                                new Stream_Element_Array'
                                                  (Payload (Payload'First
                                                            .. Last)),
                                                End_Stream => False);
                                 Ends    : constant Boolean :=
                                             Frame.Has_Flag
                                               (HTTP2.Frame.End_Stream_Flag);
                                 Rest    : constant HTTP2.Frame.Data.Object :=
                                             HTTP2.Frame.Data.Create
                                               (Stream_Id,
                                                new Stream_Element_Array'
                                                  (Payload (Last + 1
                                                            .. Payload'Last)),
                                                End_Stream => Ends);
                              begin
                                 Stream.Send_Frame (Part);
                                 Ctx.Settings.Update_Flow_Control_Window
                                   (-Window);
                                 Answers.Replace_Element
                                   (Answers.First_Index, Rest);
                              end;

                              --  The window is now exhausted

                              exit;
                           end if;
                        end;
                     end if;

                     Stream.Send_Frame (Frame);

                     --  Update connection Flow Control Window

                     if Frame.Kind = K_Data then
                        Ctx.Settings.Update_Flow_Control_Window
                          (-Natural (Frame.Length));
                        Data_Sent := True;
                     end if;

                     if Frame.Has_Flag (HTTP2.Frame.End_Stream_Flag) then
                        Log_Commit
                          (Ctx.HTTP.all, Stream.Response.all,
                           Stream.Status.all, Stream.Bytes_Sent);
                     end if;
                  end if;

                  Answers.Delete_First;

                  --  The stream may now be closed with nothing more to send

                  if Stream_Id /= 0 then
                     Check_Closed (Stream_Id);
                  end if;
               end;
            end loop;

            exit Send_Answers when not Data_Sent
              or else Deferred_Messages.Is_Empty
              or else Has_Pending_Data
              or else Net.Buffered.Pending (Sock.all) > 0;
         end loop Send_Answers;

         LA.Server.Slots.Mark_Phase (LA.Line, Client_Header);

         if Active_Streams = 0
           and then Deferred_Messages.Is_Empty
           and then Answers.Is_Empty
         then
            if Will_Close then
               --  The connection is closed by the server, a GOAWAY frame
               --  tells the client which streams have been processed (RFC
               --  7540 6.8).

               if not Peer_GoAway then
                  HTTP2.Frame.GoAway.Create
                    (Stream_Id => Last_SID,
                     Error     => C_No_Error).Send (Sock.all);
               end if;

               exit For_Every_Frame;

            elsif not Next_Request_Or_Give_Back (LA, Sock, H2_Ref) then
               exit For_Every_Frame;
            end if;
         end if;

         --  Get frame

         declare
            Frame      : constant HTTP2.Frame.Object'Class :=
                           HTTP2.Frame.Read (Sock.all, Ctx.Settings.all);
            Stream_Id  : constant HTTP2.Stream_Id := Frame.Stream_Id;
            Prev_State : Stream.State_Kind;
            Error      : Error_Codes;

            procedure Go_Away (Error : HTTP2.Error_Codes; Message : String);
            --  Send GoAway frame, log message to error log and set Will_Close
            --  flag to True.

            -------------
            -- Go_Away --
            -------------

            procedure Go_Away (Error : HTTP2.Error_Codes; Message : String) is

               function Get_Status return access AWS.Status.Data;

               ----------------
               -- Get_Status --
               ----------------

               function Get_Status return access AWS.Status.Data is
                  package SM renames HTTP2.Stream.Set.Maps;
                  CS : constant SM.Cursor :=
                         (if Stream_Id = 0
                          then SM.No_Element
                          else S.Find (Stream_Id));
               begin
                  if SM.Has_Element (CS) then
                     return S (CS).Status;
                  else
                     return LA.Stat;
                  end if;
               end Get_Status;

            begin
               if Message /= "" then
                  AWS.Log.Write
                    (LA.Server.Error_Log, Get_Status.all, Message);
               end if;

               HTTP2.Frame.GoAway.Create
                 (Stream_Id => Last_SID,
                  Error => Error,
                  Code => Messages.S400,
                  Message => Message).Send (Sock.all);

               Will_Close := True;
            end Go_Away;

         begin
            if HTTP2.Debug then
               Frame.Dump ("GET");
            end if;

            --  First check that the possibly new stream id is not below
            --  last stream id.

            if Header_Block /= 0
              and then (Frame.Kind /= K_Continuation
                        or else Stream_Id /= Header_Block)
            then
               --  A header block must be followed by the CONTINUATION frames
               --  of the same stream up to its end, any other frame
               --  including an unknown extension frame is a connection error
               --  (RFC 7540 5.5, 6.2 and 6.10).

               Go_Away
                 (C_Protocol_Error, "frame in the middle of a header block");

               exit For_Every_Frame;

            elsif Frame.Kind = K_Invalid
              and then Frame.Is_Valid (Ctx.Settings.all, Error)
            then
               --  A frame of an unknown type is ignored and discarded, its
               --  payload has been skipped when reading it (RFC 7540 4.1 and
               --  5.5). A too large frame is handled below as an invalid
               --  frame.

               null;

            elsif Frame.Kind = K_Push_Promise then
               --  A server cannot receive a push-promise frame

               Go_Away
                 (C_Protocol_Error,
                  "server cannot receive a push-promise frame");

               exit For_Every_Frame;

            elsif not Frame.Is_Defined then
               Go_Away (C_Protocol_Error, "empty frame " & Frame.Kind'Img);

               exit For_Every_Frame;

            elsif not Frame.Is_Valid (Ctx.Settings.all, Error) then
               --  Send a GOAWAY response right now

               Go_Away (Error, "invalid frame " & Frame.Kind'Img);

               exit For_Every_Frame;

            elsif Frame.Kind = K_GoAway then
               --  The client does not open new streams anymore and the
               --  connection is closed after the answers of the requests
               --  already received have been sent (RFC 7540 6.8). If the
               --  connection is closed on an error it is closed now.

               Will_Close := True;
               Peer_GoAway := True;

               exit For_Every_Frame when
                 HTTP2.Frame.GoAway.Object (Frame).Error /= C_No_Error;

            elsif Stream_Id = 0 then
               Handle_Control_Frame (Frame, Error);

               if Error /= HTTP2.C_No_Error then
                  Go_Away (Error, "invalid control frame " & Frame.Kind'Img);

                  exit For_Every_Frame;
               end if;

            else
               --  Record the stream of a header block not ended

               Header_Block :=
                 (if Frame.Kind in K_Headers | K_Continuation
                    and then not Frame.Has_Flag
                                   (HTTP2.Frame.End_Headers_Flag)
                  then Stream_Id
                  else 0);

               if not S.Contains (Stream_Id) then
                  if Stream_Id <= Last_SID then
                     --  A closed stream not kept anymore, or a stream not
                     --  used with an id below the last stream id which is
                     --  implicitly closed (RFC 7540 5.1.1).

                     case Frame.Kind is
                        when K_Priority | K_Window_Update | K_RST_Stream =>
                           --  These frames can be received on a closed
                           --  stream, they are ignored (RFC 7540 5.1).

                           null;

                        when K_Headers =>
                           --  A new stream must have an id above all the
                           --  streams already opened (RFC 7540 5.1.1).

                           Go_Away
                             (C_Protocol_Error,
                              "stream id below the last stream id");
                           exit For_Every_Frame;

                        when others =>
                           Go_Away
                             (C_Stream_Closed,
                              "frame received on a closed stream");
                           exit For_Every_Frame;
                     end case;

                  elsif Frame.Kind = K_Priority then
                     --  A PRIORITY frame does not open an idle stream (RFC
                     --  7540 5.1), there is nothing to record as the streams
                     --  are served in turn.

                     null;

                  elsif Active_Streams >= Max_Stream then
                     Go_Away
                       (C_Protocol_Error, "too many streams were opened");
                     exit For_Every_Frame;

                  else
                     Last_SID := Stream_Id;

                     S.Insert (Stream_Id, Create_Stream (Stream_Id));
                  end if;
               end if;

               if S.Contains (Stream_Id) then
                  --  Keep current stream state before changing the state to
                  --  conform to live-cycle. (RFC 7540 5.1).

                  Prev_State := S (Stream_Id).State;

                  S (Stream_Id).Received_Frame (Ctx, Frame, Error);

                  if Error = C_Flow_Control_Error then
                     --  The flow-control window of the stream is above the
                     --  maximum, this is a stream error (RFC 7540 6.9.1).

                     Reset_Stream (Stream_Id, Error);

                  elsif Error = C_Protocol_Error
                    and then Stream."="
                               (S (Stream_Id).Error_Detail,
                                Stream.Error_Content_Length)
                  then
                     --  The content-length is not the length of the DATA
                     --  frames payload, the request is malformed which is a
                     --  stream error (RFC 7540 8.1.2.6).

                     Reset_Stream (Stream_Id, Error);

                  elsif Error /= C_No_Error then
                     Go_Away
                       (Error,
                        Error'Img & " from Received_Frame "
                        & S (Stream_Id).Error_Detail'Img);
                     exit For_Every_Frame;

                  elsif Frame.Kind = K_RST_Stream then
                     --  The stream has been reset by the client, no more
                     --  frame can be sent on it: the answer being sent, if
                     --  any, is dropped (RFC 7540 5.4.2 and 6.4).

                     Cancel (Stream_Id);

                  elsif S (Stream_Id).Headers_Too_Large
                    and then S (Stream_Id).Upload_State = Stream.Upload_Idle
                  then
                     --  The request header list is larger than the server
                     --  limit, it has been discarded. The request is answered
                     --  with an error without calling the user's callback (RFC
                     --  7540 10.5.1). The body, if any, is discarded and the
                     --  stream is reset once the answer is sent.

                     LA.Server.Slots.Mark_Phase (LA.Line, Server_Processing);
                     S (Stream_Id).Upload_Decision (Allow => False);

                     Deferred_Messages.Append
                       (Handle_Message
                          (S (Stream_Id),
                           "Request header fields too large",
                           Error_Code => Messages.S431));

                  elsif S (Stream_Id).Is_Message_Ready
                    and then Prev_State < Stream.Half_Closed_Remote
                  then
                     LA.Server.Slots.Mark_Phase (LA.Line, Server_Processing);

                     if S (Stream_Id).Upload_State
                       = Stream.Upload_Accepted
                     then
                        Handle_Body (S (Stream_Id));
                        Deferred_Messages.Append
                          (Handle_Message (S (Stream_Id)));

                     elsif S (Stream_Id).Upload_State
                       /= Stream.Upload_Rejected
                     then
                        Handle_Request (Stream_Id);
                     end if;

                  elsif S (Stream_Id).Upload_State = Stream.Upload_Oversize
                  then
                     --  The upload size limit is exceeded, either from the
                     --  content-length header or while receiving a body
                     --  without content-length. Answer now without waiting
                     --  for the body.

                     LA.Server.Slots.Mark_Phase (LA.Line, Server_Processing);
                     Handle_Request (Stream_Id);
                  end if;

                  --  The stream may now be closed and have nothing more to
                  --  send.

                  Check_Closed (Stream_Id);
               end if;
            end if;
         end;

      end loop For_Every_Frame;

      --  If not closed by the server the socket has been given back to the
      --  acceptor.

      if Will_Close then
         Linger;
      end if;
   end;

exception
   when E : Net.Socket_Error =>
      Will_Close := True;

      if HTTP2.Debug then
         Ada.Text_IO.Put_Line ("#ex " & Exception_Message (E));
      end if;

   when E : HTTP2.Protocol_Error =>
      Will_Close := True;

      AWS.Log.Write
        (LA.Server.Error_Log,
         LA.Stat.all,
         Utils.CRLF_2_Spaces (Exception_Information (E)));

      --  A connection error, it is reported with a GOAWAY frame (RFC 7540
      --  5.4.1) whose error code is in the exception message.

      declare
         use type HTTP2.Error_Codes;
         Code : constant HTTP2.Error_Codes :=
                  HTTP2.Exception_Code (Exception_Message (E));
      begin
         HTTP2.Frame.GoAway.Create
           (Stream_Id => Last_SID,
            Error     => (if Code = HTTP2.C_No_Error
                          then HTTP2.C_Protocol_Error
                          else Code)).Send (Sock.all);
      exception
         when Net.Socket_Error =>
            null;
      end;

      Process_Error (E);

      Linger;

   when E : Net.Buffered.Data_Overflow
      | Parameters.Too_Long_Parameter
      | Parameters.Too_Many_Parameters
      =>
      --  The upload size limit errors (Upload_Size_Limit_Error) are handled on
      --  the request stream (see Handle_Message), a Storage_Error is a server
      --  failure handled below.

      if HTTP2.Debug then
         Ada.Text_IO.Put_Line ("#ex " & Exception_Message (E));
      end if;

      Will_Close := True;

      HTTP2.Frame.GoAway.Create
        (Stream_Id => Last_SID,
         Error     => AWS.HTTP2.C_Refused_Stream,
         Code      => (if Exception_Identity (E) =
                         Parameters.Too_Many_Parameters'Identity
                       then Messages.S403
                       else Messages.S400),
         Message   => Exception_Message (E)).Send (Sock.all);

      Process_Error (E);

      Linger;

   when E : others =>
      Will_Close := True;

      AWS.Log.Write
        (LA.Server.Error_Log,
         LA.Stat.all,
         Utils.CRLF_2_Spaces (Exception_Information (E)));

      Process_Error (E);

      LA.Server.Slots.Mark_Phase (LA.Line, Server_Response);

      HTTP2.Frame.GoAway.Create
        (Stream_Id => Last_SID,
         Error     => AWS.HTTP2.C_Internal_Error,
         Code      => Messages.S500,
         Message   => Response.Message_Body (Error_Answer)).Send (Sock.all);

      Linger;
end Protocol_Handler_V2;
