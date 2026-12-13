with Ada.Text_IO; use Ada.Text_IO;
procedure Recothers is
   type R is record A, B : Integer; end record;
   V : R := (A => 1, others => 2);
begin
   Put_Line (Integer'Image (V.A) & "," & Integer'Image (V.B));
end Recothers;
