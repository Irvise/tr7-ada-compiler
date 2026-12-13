with Ada.Text_IO; use Ada.Text_IO;
procedure Constcomp is
   type R is record X, Y : Integer; end record;
   C : constant R := (X => 1, Y => 2);
   S : constant String := "abc";
begin
   C.X := 9;
   S (1) := 'X';
   Put_Line (Integer'Image (C.X));
end Constcomp;
