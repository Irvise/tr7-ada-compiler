with Ada.Numerics.Float_Random;
with Ada.Numerics.Discrete_Random;
with Ada.Text_IO; use Ada.Text_IO;

procedure Numerics_Random is
   type Small is range -10 .. 10;
   type Color is (Red, Green, Blue);

   package D is new Ada.Numerics.Discrete_Random (Small);
   package C is new Ada.Numerics.Discrete_Random (Color);

   FG1, FG2 : Ada.Numerics.Float_Random.Generator;
   DG1, DG2 : D.Generator;
   CG1      : C.Generator;

   FS1, FS2 : Ada.Numerics.Float_Random.State;
   DS1, DS2 : D.State;
   CS1      : C.State;

   F1, F2 : Ada.Numerics.Float_Random.Uniformly_Distributed;
   X1, X2 : Small;
   Y1, Y2 : Color;
   OK     : Boolean := True;

   use type Ada.Numerics.Float_Random.State;
   use type D.State;
   use type C.State;
begin
   Ada.Numerics.Float_Random.Save (Gen => FG1, To_State => FS1);
   Ada.Numerics.Float_Random.Save (FG2, FS2);
   Put_Line ("initial-state=" & Boolean'Image (FS1 = FS2));

   F1 := Ada.Numerics.Float_Random.Random (FG1);
   F2 := Ada.Numerics.Float_Random.Random (Gen => FG2);
   Put_Line ("initial-values=" & Boolean'Image (F1 = F2));

   D.Save (Gen => DG1, To_State => DS1);
   D.Save (DG2, DS2);
   Put_Line ("d-initial-state=" & Boolean'Image (DS1 = DS2));
   X1 := D.Random (DG1);
   X2 := D.Random (DG2);
   Put_Line ("d-initial-values=" & Boolean'Image (X1 = X2));

   Ada.Numerics.Float_Random.Reset (Gen => FG1, Initiator => 12345);
   Ada.Numerics.Float_Random.Reset (FG2, 12345);
   F1 := Ada.Numerics.Float_Random.Random (FG1);
   F2 := Ada.Numerics.Float_Random.Random (FG2);
   Put_Line ("float-reset=" & Boolean'Image (F1 = F2));

   D.Reset (Gen => DG1, Initiator => 777);
   D.Reset (DG2, 777);
   Put_Line ("d-reset=" & Boolean'Image (D.Random (DG1) = D.Random (DG2)));

   Ada.Numerics.Float_Random.Reset (FG1, 9);
   for I in 1 .. 10 loop
      F1 := Ada.Numerics.Float_Random.Random (FG1);
   end loop;
   Ada.Numerics.Float_Random.Save (FG1, FS1);
   F1 := Ada.Numerics.Float_Random.Random (FG1);
   Ada.Numerics.Float_Random.Reset (FG1, FS1);
   F2 := Ada.Numerics.Float_Random.Random (FG1);
   Put_Line ("float-save-restore=" & Boolean'Image (F1 = F2));

   FS2 := Ada.Numerics.Float_Random.Value
            (Ada.Numerics.Float_Random.Image (FS1));
   Put_Line ("float-image-value=" & Boolean'Image (FS1 = FS2));

   D.Reset (DG1, 999);
   D.Save (DG1, DS1);
   X1 := D.Random (DG1);
   D.Reset (DG1, DS1);
   X2 := D.Random (DG1);
   Put_Line ("d-save-restore=" & Boolean'Image (X1 = X2));

   DS2 := D.Value (D.Image (DS1));
   Put_Line ("d-image-value=" & Boolean'Image (DS1 = DS2));

   C.Reset (CG1, 55);
   C.Save (CG1, CS1);
   Y1 := C.Random (CG1);
   C.Reset (CG1, C.Value (C.Image (CS1)));
   Y2 := C.Random (CG1);
   Put_Line ("c-image-value=" & Boolean'Image (Y1 = Y2));

   Put_Line ("widths=" &
             Boolean'Image (Ada.Numerics.Float_Random.Max_Image_Width > 0
                            and D.Max_Image_Width > 0));

   Ada.Numerics.Float_Random.Reset (FG1);
   D.Reset (DG1);

   for I in 1 .. 500 loop
      F1 := Ada.Numerics.Float_Random.Random (FG1);
      if F1 < 0.0 or else F1 > 1.0 then
         OK := False;
      end if;

      X1 := D.Random (DG1);
      if X1 < Small'First or else X1 > Small'Last then
         OK := False;
      end if;

      X1 := D.Random (DG1, -3, 4);
      if X1 < -3 or else X1 > 4 then
         OK := False;
      end if;

      Y1 := C.Random (CG1);
      Y1 := C.Random (CG1, Green, Blue);
      if Y1 < Green or else Y1 > Blue then
         OK := False;
      end if;
   end loop;

   Put_Line ("ranges=" & Boolean'Image (OK));
end Numerics_Random;
