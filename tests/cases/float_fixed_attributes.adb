with Ada.Text_IO; use Ada.Text_IO;

procedure Float_Fixed_Attributes is
   type Fl is digits 6;
   type Fx is delta 0.0625 range -100.0 .. 100.0;

   X : Fl := 0.5;
   F : Fx := 0.0625;
   T : constant := Float'Truncation (1.9);
   N : constant := Float'Truncation (-1.9);
   Sm : constant := Fx'Small;
begin
   Put_Line (Float'Image (Float (T)) & Float'Image (Float (N)));
   Put_Line (Boolean'Image (Fl'Machine_Rounds) &
             Boolean'Image (Fx'Machine_Rounds));
   Put_Line (Float'Image (Float (Sm)));
   Put_Line (Float'Image (Float (Fx'Succ (F))));
   Put_Line (Float'Image (Float (Fx'Pred (F))));
   Put_Line (Boolean'Image (Fl'Pred (X) < X));
   Put_Line (Boolean'Image (Fl'Succ (X) > X));
   Put_Line (Boolean'Image (Fl'Machine (X) = X));
end Float_Fixed_Attributes;
