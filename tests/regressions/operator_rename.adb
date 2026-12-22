with Ada.Text_IO; use Ada.Text_IO;
procedure Operator_Rename is
   function Addi (X, Y : Integer) return Integer renames "+";
begin
   Put_Line (Integer'Image (Addi (2, 3)));
end Operator_Rename;
