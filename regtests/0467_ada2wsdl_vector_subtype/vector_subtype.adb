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

--  Test ada2wsdl with vectors whose element is a subtype, the service is
--  called with the code generated from the WSDL.

with Ada.Strings.Unbounded;
with Ada.Text_IO;

with AWS.Config.Set;
with AWS.MIME;
with AWS.Response;
with AWS.Server.Status;
with AWS.Status;

with SOAP.Dispatchers.Callback;
with SOAP.Message.Payload;

with Items_Service.Client;
with Items_Service.Server;
with Items_Service.Types;

procedure Vector_Subtype is

   use Ada.Strings.Unbounded;
   use Ada.Text_IO;
   use AWS;
   use Items_Service.Types;

   function Count (I : N1_Item_Set_Type) return Integer;
   --  Output the values and return the number of items

   function HTTP_CB (Request : Status.Data) return Response.Data is
     (Response.Build (MIME.Text_Plain, "HTTP"));

   -----------
   -- Count --
   -----------

   function Count (I : N1_Item_Set_Type) return Integer is
   begin
      for E of I.Loc loop
         Put_Line ("loc" & E.X'Image & E.Y'Image);
      end loop;

      for E of I.Low loop
         Put_Line ("low" & E'Image);
      end loop;

      for E of I.Nat loop
         Put_Line ("nat" & E'Image);
      end loop;

      for E of I.Txt loop
         Put_Line ("txt " & To_String (Unbounded_String (E)));
      end loop;

      for E of I.Ver loop
         Put_Line ("ver" & E'Image);
      end loop;

      return Integer (I.Loc.Length) + Integer (I.Low.Length)
        + Integer (I.Nat.Length) + Integer (I.Txt.Length)
        + Integer (I.Ver.Length);
   end Count;

   function Count_CB is new Items_Service.Server.Count_CB (Count);

   function SOAP_CB
     (SOAPAction : String;
      Payload    : SOAP.Message.Payload.Object;
      Request    : Status.Data) return Response.Data is
     (Count_CB (SOAPAction, Payload, Request));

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
         Items_Service.Schema),
      CNF);

   declare
      Set : constant N1_Item_Set_Type :=
              (Loc => [(X => 1, Y => 2), (X => 3, Y => 4)],
               Low => [5],
               Nat => [0, 7],
               Txt => [N1_Text_Type (To_Unbounded_String ("a<b"))],
               Ver => [2, 3]);
   begin
      Put_Line
        ("count"
         & Items_Service.Client.Count
             (Set, Server.Status.Local_URL (WS))'Image);
   end;

   Server.Shutdown (WS);
end Vector_Subtype;
