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

--  Test ada2wsdl with vectors declared in another package, or whose element is
--  declared in another package. The service is called with the code generated
--  from the WSDL.

with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Message.Payload;

with Api_Service.Client;
with Api_Service.Server;
with Api_Service.Types;

procedure Vector_Package is

   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use Api_Service.Types;

   use all type N1_Color_Type;

   function Bounds (S : Shapes_Type) return Points_Type;
   --  Returns the first point of each shape

   function Count
     (D : Drawing_Type;
      N : Numbers_Type;
      S : Smalls_Type;
      U : Used_Numbers_Type) return Integer is
     (1_000 * Integer (D.Palette.Length) + 100 * Integer (D.Names.Length)
      + Integer (N.First_Element) + Integer (S.First_Element)
      + Integer (U.Last_Element));

   function HTTP_CB (Request : Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "HTTP"));

   ------------
   -- Bounds --
   ------------

   function Bounds (S : Shapes_Type) return Points_Type is
      Result : Points_Type;
   begin
      for E of S loop
         Result.Append (E.Border.First_Element);
      end loop;

      return Result;
   end Bounds;

   function Bounds_CB is new Api_Service.Server.Bounds_CB (Bounds);
   function Count_CB is new Api_Service.Server.Count_CB (Count);

   function SOAP_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (if SOAPAction = "Bounds"
      then Bounds_CB (SOAPAction, Payload, Request)
      else Count_CB (SOAPAction, Payload, Request));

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
         Api_Service.Schema),
      CNF);

   declare
      URL : constant String := Server.Status.Local_URL (WS);

      Shapes  : constant Shapes_Type :=
                  [(Border => [(X => 1, Y => 2), (X => 3, Y => 4)]),
                   (Border => [(X => 5, Y => 6)])];
      Drawing : constant Drawing_Type :=
                  (Palette => [Red, Blue],
                   Names   => [To_Unbounded_String ("a<b")]);
   begin
      for P of Api_Service.Client.Bounds (Shapes, URL) loop
         Put_Line ("point" & P.X'Image & P.Y'Image);
      end loop;

      Put_Line
        ("count"
         & Api_Service.Client.Count
             (Drawing, [10], [2], [7, 30], URL)'Image);
   end;

   Server.Shutdown (WS);
end Vector_Package;
