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

with Ada.Characters.Handling;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded;

with GNATCOLL.JSON;

with AWS.Response;
with AWS.URL;

with SOAP.Message.JSON;
with SOAP.Message.Payload;
with SOAP.Types;

package body SOAP.Client.REST is

   use Ada;
   use Ada.Strings.Maps;
   use Ada.Strings.Unbounded;

   To_Encode : constant Character_Set :=
                 not (To_Set
                        (Character_Ranges'
                           (('a', 'z'), ('A', 'Z'), ('0', '9')))
                      or To_Set ("-._~"));
   --  All characters but the unreserved ones (RFC 3986, 2.3)

   To_Encode_In_Path : constant Character_Set :=
                         To_Encode - To_Set ("/:@!$&'()*+,;=");
   --  As above for a full path (RFC 3986, 3.3)

   function Error_Message (R : AWS.Response.Data) return String;
   --  Returns the message of REST_Error for the answer R

   function Get_Media_Type (Content_Type : String) return String;
   --  Returns the media type in lower case and without the parameters

   function Get_Path
     (Path : String; Params : Parameters.List) return String;
   --  Returns the encoded path with the values of the parameters

   function Get_Query (Params : Parameters.List) return String;
   --  Returns the encoded query with the leading question mark, or the empty
   --  string if there is no parameter.

   ----------
   -- Call --
   ----------

   function Call
     (Connection   : in out AWS.Client.HTTP_Connection;
      Method       : AWS.Status.Request_Method;
      Path         : String;
      In_Path      : Parameters.List := Parameters.Empty_List;
      In_Query     : Parameters.List := Parameters.Empty_List;
      In_Body      : Parameters.List := Parameters.Empty_List;
      In_Content   : Parameters.List := Parameters.Empty_List;
      Request_Type : String := AWS.MIME.Application_JSON;
      Reply_Type   : String := AWS.MIME.Application_JSON) return String
   is
      URI      : constant String :=
                   Get_Path (Path, In_Path) & Get_Query (In_Query);
      Has_Body : constant Boolean :=
                   Parameters.Argument_Count (In_Body) > 0
                   or else Parameters.Argument_Count (In_Content) > 0;
      Content  : constant String :=
                   (if Parameters.Argument_Count (In_Content) > 0
                    then Message.JSON.Image
                           (Parameters.Argument (In_Content, 1))
                    elsif Has_Body
                    then Message.JSON.Image
                           (Message.Payload.Build ("", In_Body))
                    else "");
      Headers  : AWS.Client.Header_List;
      Result   : AWS.Response.Data;
   begin
      Headers.Add
        (AWS.Messages.Accept_Token,
         Reply_Type & ", "
         & AWS.MIME.Application_Problem_JSON);

      if Has_Body then
         Headers.Add
           (AWS.Messages.Content_Type_Token, Request_Type);
      end if;

      case Method is
         when AWS.Status.GET =>
            AWS.Client.Get (Connection, Result, URI, Headers => Headers);

         when AWS.Status.POST =>
            AWS.Client.Post
              (Connection, Result, Content, URI => URI, Headers => Headers);

         when AWS.Status.PUT =>
            AWS.Client.Put (Connection, Result, Content, URI, Headers);

         when AWS.Status.PATCH =>
            AWS.Client.Patch
              (Connection, Result, Content, URI => URI, Headers => Headers);

         when AWS.Status.DELETE =>
            AWS.Client.Delete (Connection, Result, Content, URI, Headers);

         when others =>
            raise Program_Error with "method not supported";
      end case;

      if AWS.Response.Status_Code (Result) not in AWS.Messages.Success then
         raise REST_Error with Error_Message (Result);
      end if;

      return AWS.Response.Message_Body (Result);
   end Call;

   -------------------
   -- Error_Message --
   -------------------

   function Error_Message (R : AWS.Response.Data) return String is
      use GNATCOLL.JSON;

      Status  : constant AWS.Messages.Status_Code :=
                  AWS.Response.Status_Code (R);
      Media   : constant String :=
                  Get_Media_Type (AWS.Response.Content_Type (R));
      Content : constant String := AWS.Response.Message_Body (R);

      function Image (Title, Detail : String) return String is
        (AWS.Messages.Image (Status) & ' '
         & (if Title = "" then AWS.Messages.Reason_Phrase (Status) else Title)
         & (if Detail = "" then "" else ": " & Detail));

      function Member (Object : JSON_Value; Name : String) return String is
        (if Object.Has_Field (Name)
           and then Object.Get (Name).Kind = JSON_String_Type
         then Object.Get (Name)
         else "");
      --  A member with the wrong type is ignored (RFC 9457, 3.1)

   begin
      if Media = AWS.MIME.Application_Problem_JSON then
         declare
            Problem : constant Read_Result := Read (Content);
         begin
            if Problem.Success
              and then Problem.Value.Kind = JSON_Object_Type
            then
               return Image
                 (Member (Problem.Value, "title"),
                  Member (Problem.Value, "detail"));
            end if;
         end;

      elsif Media = AWS.MIME.Text_Plain then
         --  In particular the errors reported by AWS.Client
         return Image ("", Content);
      end if;

      return Image ("", "");
   end Error_Message;

   --------------------
   -- Get_Media_Type --
   --------------------

   function Get_Media_Type (Content_Type : String) return String is
      Last : constant Natural := Strings.Fixed.Index (Content_Type, ";");
   begin
      return Characters.Handling.To_Lower
        (Strings.Fixed.Trim
           ((if Last = 0
             then Content_Type
             else Content_Type (Content_Type'First .. Last - 1)),
            Strings.Both));
   end Get_Media_Type;

   --------------
   -- Get_Path --
   --------------

   function Get_Path
     (Path : String; Params : Parameters.List) return String
   is
      First : constant Natural := Strings.Fixed.Index (Path, "{");
      Last  : constant Natural := Strings.Fixed.Index (Path, "}");
   begin
      if First = 0 or else Last < First then
         return AWS.URL.Encode (Path, To_Encode_In_Path);
      end if;

      declare
         Name  : constant String := Path (First + 1 .. Last - 1);
         Value : constant String :=
                   Message.JSON.Parameter_Image
                     (Parameters.Argument (Params, Name));
      begin
         if Value in "" | "." | ".." then
            raise Types.Data_Error with
              Name & ": value """ & Value & """ not possible in a path";
         end if;

         return AWS.URL.Encode
             (Path (Path'First .. First - 1), To_Encode_In_Path)
           & AWS.URL.Encode (Value, To_Encode)
           & Get_Path (Path (Last + 1 .. Path'Last), Params);
      end;
   end Get_Path;

   ---------------
   -- Get_Query --
   ---------------

   function Get_Query (Params : Parameters.List) return String is
      Result : Unbounded_String;

      procedure Append (Name : String; Value : Types.Object'Class);
      --  Append a parameter

      ------------
      -- Append --
      ------------

      procedure Append (Name : String; Value : Types.Object'Class) is
      begin
         Append
           (Result,
            (if Result = Null_Unbounded_String then '?' else '&')
            & AWS.URL.Encode (Name, To_Encode)
            & '='
            & AWS.URL.Encode
                (Message.JSON.Parameter_Image (Value), To_Encode));
      end Append;

   begin
      for K in 1 .. Parameters.Argument_Count (Params) loop
         declare
            P : constant Types.Object'Class := Parameters.Argument (Params, K);
         begin
            if P in Types.SOAP_Array'Class then
               for Item of Types.V (Types.Composite'Class (P)) loop
                  Append (Types.Name (P), Item);
               end loop;

            else
               Append (Types.Name (P), P);
            end if;
         end;
      end loop;

      return To_String (Result);
   end Get_Query;

   -----------------
   -- Status_Code --
   -----------------

   function Status_Code
     (E : Ada.Exceptions.Exception_Occurrence) return AWS.Messages.Status_Code
   is
      Message : constant String := Exceptions.Exception_Message (E);
   begin
      return AWS.Messages.Status_Code'Value
        ('S' & Message (Message'First .. Message'First + 2));
   end Status_Code;

end SOAP.Client.REST;
