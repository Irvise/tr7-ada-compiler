with Ada.Text_IO; use Ada.Text_IO;

procedure Fixed_Point_Small_Representation is
   type FT is delta 1.0 range -4.0 .. 4.0;
   for FT'Small use 0.01;
   type Derived_FT is new FT;

   A : FT := -2.7;
   B : FT := FT (4.0 / 6.0);
   C : FT := A + B;
   D : Derived_FT := -2.7;
   E : Derived_FT := Derived_FT (4.0 / 6.0);
begin
   Put_Line (Float'Image (Float (C)));
   Put_Line (Float'Image (Float (D + E)));
   Put_Line (Float'Image (Float (FT'Small)));
   Put_Line (Float'Image (Float (Derived_FT'Small)));
end Fixed_Point_Small_Representation;
