with Ada.Text_IO; use Ada.Text_IO;
procedure Lit is
   N : Integer := 16#FF#;
   B : Integer := 2#1010#;
   S : String := "a""b";
   C : Character := ''';
begin
   Put_Line (Integer'Image (N));
   Put_Line (Integer'Image (B));
   Put_Line (S);
   Put_Line (Character'Image (C));
end Lit;
