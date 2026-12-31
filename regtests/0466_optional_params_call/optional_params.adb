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

pragma Ada_2022;

--  Test that the optional parameters are read before calling the routine of
--  the user, for functions and procedures. Also test the repeated elements
--  used as parameters or as result.

with Ada.Exceptions;
with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Message.Payload;

with Optional.Client;
with Optional.Server;
with Optional.Types;

procedure Optional_Params is

   use Ada.Exceptions;
   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use Optional.Types;

   function HTTP_CB (Request : Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "HTTP"));

   function SOAP_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data;

   --  Implementation of the services

   function Items (I : Xs_Int_Set_Type; K : Integer) return Integer is
     ([for V of I => V]'Reduce ("+", K));

   function List (N : Integer) return Xs_Int_Set_Type is
     (if N = 0 then [] else [for K in 1 .. N => 10 * K]);

   function Maybe (N : Integer) return Xs_Int_Set_Type is
     (if N = 0 then [] else [N]);

   function Points
     (P : Tns_Point_Set_Type;
      S : Xs_String_Set_Type;
      C : Tns_Code_Set_Type) return Tns_Point_Set_Type;
   --  Returns the points with X and Y exchanged, then the lengths of S and the
   --  sum of C.

   function Rec (P : Tns_Point_Set_Type) return Rec_Result is
     (if P.Is_Empty then (-1, -1) else (P (1).Y, P (1).X));

   function Simple
     (A      : Integer;
      B      : Xs_Int_Set_Type;
      V_Type : Xs_String_Set_Type) return Integer is
     (A + (if B.Is_Empty then 0 else B (1))
      + (if V_Type.Is_Empty then 0 else Length (V_Type (1))));

   procedure Store (A : Xs_Int_Set_Type);

   function Text (A : Xs_String_Set_Type) return String is
     (if A.Is_Empty then "none" else '[' & To_String (A (1)) & ']');

   function Two (A : Xs_Int_Set_Type) return Two_Result is
     (if A.Is_Empty then (0, 0) else (A (1), 2 * A (1)));

   ------------
   -- Points --
   ------------

   function Points
     (P : Tns_Point_Set_Type;
      S : Xs_String_Set_Type;
      C : Tns_Code_Set_Type) return Tns_Point_Set_Type
   is
      Result : Tns_Point_Set_Type := [for E of P => (X => E.Y, Y => E.X)];
   begin
      for E of S loop
         Result.Append (Tns_Point_Type'(X => Length (E), Y => 0));
      end loop;

      if not C.Is_Empty then
         Result.Append
           (Tns_Point_Type'
              (X => 0,
               Y => [for E of C => Integer (E)]'Reduce ("+", 0)));
      end if;

      return Result;
   end Points;

   -----------
   -- Store --
   -----------

   procedure Store (A : Xs_Int_Set_Type) is
   begin
      Put_Line
        ("store"
         & (if A.Is_Empty then " none" else A.First_Element'Image));
   end Store;

   function Items_CB is new Optional.Server.Items_CB (Items);
   function List_CB is new Optional.Server.List_CB (List);
   function Maybe_CB is new Optional.Server.Maybe_CB (Maybe);
   function Points_CB is new Optional.Server.Points_CB (Points);
   function Rec_CB is new Optional.Server.Rec_CB (Rec);
   function Simple_CB is new Optional.Server.Simple_CB (Simple);
   function Store_CB is new Optional.Server.Store_CB (Store);
   function Text_CB is new Optional.Server.Text_CB (Text);
   function Two_CB is new Optional.Server.Two_CB (Two);

   -------------
   -- SOAP_CB --
   -------------

   function SOAP_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (if SOAPAction = "Items"
      then Items_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "List"
      then List_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "Maybe"
      then Maybe_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "Points"
      then Points_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "Rec"
      then Rec_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "Simple"
      then Simple_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "Store"
      then Store_CB (SOAPAction, Payload, Request)
      elsif SOAPAction = "Text"
      then Text_CB (SOAPAction, Payload, Request)
      else Two_CB (SOAPAction, Payload, Request));

   WS  : Server.HTTP;
   CNF : Config.Object;

begin
   Config.Set.Server_Host (CNF, "localhost");
   Config.Set.Server_Port (CNF, 0);

   Server.Start
     (WS,
      SOAP.Dispatchers.Callback.Create
        (HTTP_CB'Unrestricted_Access,
         SOAP_CB'Unrestricted_Access,
         Optional.Schema),
      CNF);

   declare
      package Client renames Optional.Client;

      URL : constant String := Server.Status.Local_URL (WS);

      procedure Put (R : Rec_Result);
      --  Output R

      procedure Put (Name : String; V : Xs_Int_Set_Type);
      --  Output all the values in V

      procedure Put (V : Tns_Point_Set_Type);
      --  Output all the points in V

      ---------
      -- Put --
      ---------

      procedure Put (R : Rec_Result) is
      begin
         Put_Line ("rec" & R.X'Image & R.Y'Image);
      end Put;

      procedure Put (Name : String; V : Xs_Int_Set_Type) is
      begin
         Put (Name & " :");

         for E of V loop
            Put (E'Image);
         end loop;

         New_Line;
      end Put;

      procedure Put (V : Tns_Point_Set_Type) is
      begin
         Put ("points :");

         for E of V loop
            Put (" (" & E.X'Image & E.Y'Image & ")");
         end loop;

         New_Line;
      end Put;

   begin
      Put_Line ("simple" & Client.Simple (1, Endpoint => URL)'Image);
      Put_Line ("simple" & Client.Simple (1, [20], Endpoint => URL)'Image);
      Put_Line
        ("simple"
         & Client.Simple
             (1, [20], [To_Unbounded_String ("abc")], URL)'Image);

      Put_Line ("text " & Client.Text (Endpoint => URL));
      Put_Line
        ("text " & Client.Text ([To_Unbounded_String ("a<b")], URL));

      Put (Client.Rec (Endpoint => URL));
      Put (Client.Rec ([(X => 1, Y => 2)], URL));

      Put_Line ("two" & Client.Two (Endpoint => URL).Y'Image);
      Put_Line ("two" & Client.Two ([7], URL).Y'Image);

      Client.Store (Endpoint => URL);
      Client.Store ([5], URL);

      Put_Line ("items" & Client.Items ([], 3, URL)'Image);
      Put_Line ("items" & Client.Items ([10], 3, URL)'Image);
      Put_Line ("items" & Client.Items ([10, 20], 3, URL)'Image);

      for N in 0 .. 3 loop
         Put ("list", Client.List (N, URL));
      end loop;

      Put ("maybe", Client.Maybe (0, URL));
      Put ("maybe", Client.Maybe (5, URL));

      Put (Client.Points ([(X => 1, Y => 2)], [], [], URL));
      Put
        (Client.Points
           ([(X => 1, Y => 2), (X => 3, Y => 4)],
            [To_Unbounded_String ("a<b"), To_Unbounded_String ("")],
            [5, 6], URL));

      --  At least one point is required

      begin
         Put (Client.Points ([], [], [], URL));
      exception
         when E : SOAP.SOAP_Error =>
            Put_Line (Exception_Message (E));
      end;
   end;

   Server.Shutdown (WS);
end Optional_Params;
