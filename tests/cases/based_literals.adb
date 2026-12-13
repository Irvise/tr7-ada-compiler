with Ada.Text_IO; use Ada.Text_IO;
procedure Based is
   A : Integer := 2#1010#e3;
   B : Integer := 16#FF#;
   C : Float := 16#1.8#;
begin
   Put_Line (Integer'Image (A));
   Put_Line (Integer'Image (B));
   Put_Line (Float'Image (C));
end Based;
