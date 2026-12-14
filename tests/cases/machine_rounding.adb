with Ada.Text_IO; use Ada.Text_IO;

procedure Machine_Rounding is
   F : Float := 0.49;
   G : Float := 1.51;
begin
   Put_Line (Float'Image (Float'Machine_Rounding (F)));
   Put_Line (Integer'Image (Integer (Float'Machine_Rounding (G))));
   Put_Line (Float'Image (Float'Machine_Rounding (2.4)));
end Machine_Rounding;
