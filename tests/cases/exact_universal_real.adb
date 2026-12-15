with Ada.Text_IO; use Ada.Text_IO;

procedure Exact_Universal_Real is
   C13 : constant := 1.0 / 3.0;
   C47 : constant := 4.0 / 7.0;
   C112 : constant := 13.0 / 12.0;
   Half : constant := 3.5 / 7.0;
   B : constant := 2.0 / 3.0;
   X0 : constant := 1.0;
   X1 : constant := X0 + B;
   X2 : constant := X1 + B ** 2;
   X3 : constant := X2 + B ** 3;
   X4 : constant := X3 + B ** 4;
   X5 : constant := X4 + B ** 5;
   X6 : constant := X5 + B ** 6;
   X7 : constant := X6 + B ** 7;
   Y1 : constant := B ** 8;
   Y3 : constant := Y1 - 1.0;
   Y5 : constant := B - 1.0;
   Low : constant := 16#0.AAAAAAAAAAAAAAA8#;
   High : constant := 16#0.AAAAAAAAAAAAAAAB0#;
   F : Float := Float (C13);
begin
   Put_Line (Boolean'Image (C13 - C47 = -5.0 / 21.0));
   Put_Line (Boolean'Image (C47 + C112 = 1.0 + 55.0 / 84.0));
   Put_Line (Boolean'Image (C112 - C13 = 6.0 / 8.0));
   Put_Line (Boolean'Image (0.1 * 0.1 = 0.01));
   Put_Line (Boolean'Image (C112 / C13 = 13.0 / 4.0));
   Put_Line (Boolean'Image (0.1 ** 4 = 0.0001));
   Put_Line (Boolean'Image (C13 ** (-3) = 27.0 * 0.5 * 2.0));
   Put_Line (Boolean'Image (Half = 0.1 / 0.2));
   Put_Line (Boolean'Image (X7 = 6305.0 / 2187.0));
   Put_Line (Boolean'Image (Y3 / Y5 = X7));
   Put_Line (Boolean'Image (16#F.FF#E+2 = 4095.0));
   Put_Line (Boolean'Image ((2.0 * Integer'Pos (Integer (X0))) / 3.0
                           in Low .. High));
   Put_Line (Float'Image (F));
end Exact_Universal_Real;
