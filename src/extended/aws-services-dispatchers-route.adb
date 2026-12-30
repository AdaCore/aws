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
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Streams;
with Ada.Strings.Fixed;

with AWS.Messages;
with AWS.Response.Problem;
with AWS.Response.Set;
with AWS.Server.Log;
with AWS.URL;
with AWS.Utils;

package body AWS.Services.Dispatchers.Route is

   use Ada;
   use AWS.Dispatchers;

   function Allow (Methods : Method_Maps.Map) return String;
   --  Returns the value of the Allow header

   function Call
     (Dispatcher : Handler;
      Action     : Callback;
      Request    : Status.Data;
      Path       : AWS.Parameters.List) return Response.Data;
   --  Call Action and handle its exceptions

   function Has_Body (Request : Status.Data) return Boolean;
   --  Returns True if the request has a body, uploaded or not

   function Has_Method
     (Dispatcher : Handler; Method : String) return Boolean;
   --  Returns True if Method is used by a route

   function Match
     (Route, Path : Segment_Vectors.Vector) return Boolean;
   --  Returns True if the segments of the route are matching those of Path

   function Media_Type (Content_Type : String) return String;
   --  Returns the media type in lower case and without the parameters (RFC
   --  9110, 8.3.1).

   function More_Specific
     (Left, Right : Segment_Vectors.Vector) return Boolean;
   --  Returns True if Left must be used rather than Right, both are matching
   --  the same path.

   function Same_Path
     (Left, Right : Segment_Vectors.Vector) return Boolean;
   --  Returns True if Left and Right are matching the same paths, the names
   --  can be different.

   function Split_Path (Path : String) return Segment_Vectors.Vector;
   --  Returns the segments of Path as constants. Path starts with a slash.

   function To_Segments (Path : String) return Segment_Vectors.Vector;
   --  Returns the segments of the path of a route. Raises Route_Error if it is
   --  not valid.

   procedure Write_Error
     (Request : Status.Data;
      Error   : Exceptions.Exception_Occurrence);
   --  Write the exception into the error log of the current server

   -----------
   -- Allow --
   -----------

   function Allow (Methods : Method_Maps.Map) return String is
      Result : Unbounded_String;

      procedure Add (Method : String);
      --  Add Method into Result

      ---------
      -- Add --
      ---------

      procedure Add (Method : String) is
      begin
         if Result /= Null_Unbounded_String then
            Append (Result, ", ");
         end if;

         Append (Result, Method);
      end Add;

   begin
      for C in Methods.Iterate loop
         Add (Method_Maps.Key (C));

         if Method_Maps.Key (C) = Messages.Get_Token
           and then not Methods.Contains (Messages.Head_Token)
         then
            Add (Messages.Head_Token);
         end if;
      end loop;

      return To_String (Result);
   end Allow;

   ----------
   -- Call --
   ----------

   function Call
     (Dispatcher : Handler;
      Action     : Callback;
      Request    : Status.Data;
      Path       : AWS.Parameters.List) return Response.Data
   is
      use type Response.Data_Mode;
   begin
      return Action (Request, Path);

   exception
      when E : Bad_Request =>
         return Response.Problem.Build
           (Messages.S400, Exceptions.Exception_Message (E));

      when E : others =>
         if Dispatcher.On_Error /= null then
            begin
               declare
                  Answer : constant Response.Data :=
                             Dispatcher.On_Error (Request, E);
               begin
                  if Response.Mode (Answer) /= Response.No_Data then
                     return Answer;
                  end if;
               end;

            exception
               when Hook_Error : others =>
                  Write_Error (Request, E);
                  Write_Error (Request, Hook_Error);

                  return Response.Problem.Build (Messages.S500);
            end;
         end if;

         Write_Error (Request, E);

         return Response.Problem.Build (Messages.S500);
   end Call;

   -----------
   -- Clone --
   -----------

   overriding function Clone (Dispatcher : Handler) return Handler is
      New_Dispatcher : Handler;
   begin
      if Dispatcher.Action /= null then
         New_Dispatcher.Action :=
           new AWS.Dispatchers.Handler'Class'
             (AWS.Dispatchers.Handler'Class (Dispatcher.Action.Clone));
      end if;

      New_Dispatcher.On_Error := Dispatcher.On_Error;
      New_Dispatcher.Table    := Dispatcher.Table;

      return New_Dispatcher;
   end Clone;

   --------------
   -- Dispatch --
   --------------

   overriding function Dispatch
     (Dispatcher : Handler;
      Request    : Status.Data) return Response.Data
   is
      use type Status.Request_Method;

      Path     : constant String := Status.Encoded_Path (Request);
      Method   : constant String := Status.Method (Request);
      Segments : Segment_Vectors.Vector;
      Found    : Natural := 0;
      --  Index of the route in the table
   begin
      --  Look for the path

      if Path /= "" and then Path (Path'First) = '/' then
         Segments := Split_Path (Path);

         --  The segments must be separated before being decoded (RFC 3986,
         --  2.4), a value can then contain an encoded slash.

         for S of Segments loop
            S.Value := To_Unbounded_String
              (AWS.URL.Decode_Path (To_String (S.Value)));
         end loop;

         for K in Dispatcher.Table.First_Index .. Dispatcher.Table.Last_Index
         loop
            if Match (Dispatcher.Table (K).Segments, Segments)
              and then
                (Found = 0
                 or else More_Specific
                           (Dispatcher.Table (K).Segments,
                            Dispatcher.Table (Found).Segments))
            then
               Found := K;
            end if;
         end loop;
      end if;

      if Found = 0 and then Dispatcher.Action /= null then
         return Dispatch (Dispatcher.Action.all, Request);

      elsif Status.Method (Request) = Status.EXTENSION_METHOD
        and then not Dispatcher.Has_Method (Method)
      then
         return Response.Problem.Build (Messages.S501);

      elsif Found = 0 then
         return Response.Problem.Build (Messages.S404);
      end if;

      declare
         Methods : constant Method_Maps.Map :=
                     Dispatcher.Table (Found).Methods;
         Key     : constant String :=
                     (if Method = Messages.Head_Token
                        and then not Methods.Contains (Method)
                      then Messages.Get_Token
                      else Method);
         Data    : Method_Action;
         Values  : AWS.Parameters.List;
      begin
         if not Methods.Contains (Key) then
            return Answer : Response.Data :=
              Response.Problem.Build (Messages.S405)
            do
               Response.Set.Add_Header
                 (Answer, Messages.Allow_Token, Allow (Methods));
            end return;
         end if;

         Data := Methods (Key);

         if Has_Body (Request) then
            if not Status.Is_Body_Uploaded (Request) then
               return Response.Problem.Build (Messages.S413);

            elsif Data.Body_Type /= Null_Unbounded_String
              and then Media_Type (Status.Content_Type (Request))
                       /= To_String (Data.Body_Type)
            then
               return Response.Problem.Build
                 (Messages.S415,
                  Detail => "The body must be of type "
                            & To_String (Data.Body_Type));
            end if;
         end if;

         for K in Segments.First_Index .. Segments.Last_Index loop
            declare
               S : constant Segment := Dispatcher.Table (Found).Segments (K);
            begin
               if S.Is_Name then
                  Values.Add (S.Value, Segments (K).Value, Decode => False);
               end if;
            end;
         end loop;

         return Dispatcher.Call (Data.Action, Request, Values);
      end;
   end Dispatch;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (Dispatcher : in out Handler) is
      Ref_Counter : constant Natural := Dispatcher.Ref_Counter;
   begin
      Finalize (AWS.Dispatchers.Handler (Dispatcher));

      if Ref_Counter = 1 then
         Free (Dispatcher.Action);
      end if;
   end Finalize;

   --------------
   -- Has_Body --
   --------------

   function Has_Body (Request : Status.Data) return Boolean is
      use type Streams.Stream_Element_Offset;
   begin
      return Status.Content_Length (Request) > 0
        or else
          (Status.Is_Body_Uploaded (Request)
           and then Status.Binary_Size (Request) > 0);
   end Has_Body;

   ----------------
   -- Has_Method --
   ----------------

   function Has_Method
     (Dispatcher : Handler; Method : String) return Boolean is
   begin
      return
        (for some K in
           Dispatcher.Table.First_Index .. Dispatcher.Table.Last_Index =>
             Dispatcher.Table (K).Methods.Contains (Method));
   end Has_Method;

   -----------
   -- Match --
   -----------

   function Match
     (Route, Path : Segment_Vectors.Vector) return Boolean
   is
      use type Containers.Count_Type;
   begin
      --  A dot segment is not a value (RFC 3986, 3.3). It is not removed by
      --  all clients and is unsafe if the value is used to build a file name.

      return Route.Length = Path.Length
        and then
          (for all K in Route.First_Index .. Route.Last_Index =>
             (if Route (K).Is_Name
              then To_String (Path (K).Value) not in "" | "." | ".."
              else Route (K).Value = Path (K).Value));
   end Match;

   ----------------
   -- Media_Type --
   ----------------

   function Media_Type (Content_Type : String) return String is
      Last : constant Natural := Strings.Fixed.Index (Content_Type, ";");
   begin
      return Characters.Handling.To_Lower
        (Strings.Fixed.Trim
           ((if Last = 0
             then Content_Type
             else Content_Type (Content_Type'First .. Last - 1)),
            Strings.Both));
   end Media_Type;

   -------------------
   -- More_Specific --
   -------------------

   function More_Specific
     (Left, Right : Segment_Vectors.Vector) return Boolean is
   begin
      for K in Left.First_Index .. Left.Last_Index loop
         if Left (K).Is_Name /= Right (K).Is_Name then
            return Right (K).Is_Name;
         end if;
      end loop;

      return False;
   end More_Specific;

   --------------
   -- Register --
   --------------

   procedure Register
     (Dispatcher : in out Handler;
      Method     : String;
      Path       : String;
      Action     : Callback;
      Body_Type  : String := "")
   is
      Segments : constant Segment_Vectors.Vector := To_Segments (Path);
      Data     : constant Method_Action :=
                   (Action, To_Unbounded_String (Media_Type (Body_Type)));
   begin
      if Method = ""
        or else (for some C of Method =>
                   C not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9'
                          | '-' | '_' | '.')
      then
         raise Route_Error with "wrong method '" & Method & ''';
      end if;

      for P of Dispatcher.Table loop
         if Same_Path (P.Segments, Segments) then
            if P.Path /= Path then
               raise Route_Error
                 with Path & " is the same path as " & To_String (P.Path);

            elsif P.Methods.Contains (Method) then
               raise Route_Error
                 with Method & ' ' & Path & " is already registered";
            end if;

            P.Methods.Insert (Method, Data);
            return;
         end if;
      end loop;

      Dispatcher.Table.Append
        (Path_Data'
           (Path     => To_Unbounded_String (Path),
            Segments => Segments,
            Methods  => [Method => Data]));
   end Register;

   -------------------------------
   -- Register_Default_Callback --
   -------------------------------

   procedure Register_Default_Callback
     (Dispatcher : in out Handler;
      Action     : AWS.Dispatchers.Handler'Class) is
   begin
      if Dispatcher.Action /= null then
         Free (Dispatcher.Action);
      end if;

      Dispatcher.Action := new AWS.Dispatchers.Handler'Class'(Action);
   end Register_Default_Callback;

   ---------------
   -- Same_Path --
   ---------------

   function Same_Path
     (Left, Right : Segment_Vectors.Vector) return Boolean
   is
      use type Containers.Count_Type;
   begin
      return Left.Length = Right.Length
        and then
          (for all K in Left.First_Index .. Left.Last_Index =>
             Left (K).Is_Name = Right (K).Is_Name
             and then
               (Left (K).Is_Name or else Left (K).Value = Right (K).Value));
   end Same_Path;

   ---------------------------
   -- Set_Exception_Handler --
   ---------------------------

   procedure Set_Exception_Handler
     (Dispatcher : in out Handler;
      Action     : Exception_Handler) is
   begin
      Dispatcher.On_Error := Action;
   end Set_Exception_Handler;

   ----------------
   -- Split_Path --
   ----------------

   function Split_Path (Path : String) return Segment_Vectors.Vector is
      Result : Segment_Vectors.Vector;
      First  : Positive := Path'First + 1;
   begin
      for K in First .. Path'Last + 1 loop
         if K > Path'Last or else Path (K) = '/' then
            Result.Append
              (Segment'(False, To_Unbounded_String (Path (First .. K - 1))));
            First := K + 1;
         end if;
      end loop;

      return Result;
   end Split_Path;

   -----------------
   -- To_Segments --
   -----------------

   function To_Segments (Path : String) return Segment_Vectors.Vector is

      package Name_Sets is
        new Containers.Indefinite_Ordered_Sets (String);

      Names  : Name_Sets.Set;
      Result : Segment_Vectors.Vector;
   begin
      if Path = "" or else Path (Path'First) /= '/' then
         raise Route_Error with "path '" & Path & "' must start with a slash";
      end if;

      Result := Split_Path (Path);

      for S of Result loop
         declare
            Value : constant String := To_String (S.Value);
            Last  : constant Natural := Value'Last;
         begin
            if Last > 2 and then Value (1) = '{' and then Value (Last) = '}'
            then
               S := (True, To_Unbounded_String (Value (2 .. Last - 1)));
            end if;
         end;

         if (for some C of To_String (S.Value) => C in '{' | '}') then
            raise Route_Error
              with "path " & Path & ", a name must be a full segment";

         elsif S.Is_Name then
            if Names.Contains (To_String (S.Value)) then
               raise Route_Error
                 with "path " & Path & ", duplicate name "
                      & To_String (S.Value);
            end if;

            Names.Insert (To_String (S.Value));
         end if;
      end loop;

      return Result;
   end To_Segments;

   ----------------
   -- Unregister --
   ----------------

   procedure Unregister
     (Dispatcher : in out Handler;
      Method     : String;
      Path       : String) is
   begin
      for K in Dispatcher.Table.First_Index .. Dispatcher.Table.Last_Index loop
         if Dispatcher.Table (K).Path = Path
           and then Dispatcher.Table (K).Methods.Contains (Method)
         then
            Dispatcher.Table (K).Methods.Delete (Method);

            if Dispatcher.Table (K).Methods.Is_Empty then
               Dispatcher.Table.Delete (K);
            end if;

            return;
         end if;
      end loop;

      raise Route_Error with Method & ' ' & Path & " not found";
   end Unregister;

   -----------------
   -- Write_Error --
   -----------------

   procedure Write_Error
     (Request : Status.Data;
      Error   : Exceptions.Exception_Occurrence) is
   begin
      AWS.Server.Log.Write_Error
        (AWS.Server.Get_Current.all,
         Request,
         Utils.CRLF_2_Spaces (Exceptions.Exception_Information (Error)));
   end Write_Error;

end AWS.Services.Dispatchers.Route;
