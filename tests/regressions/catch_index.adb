with Ada.Text_IO; use Ada.Text_IO;
procedure Catchindex is
   type V is array (1 .. 3) of Integer;
   A : V := (1, 2, 3);
begin
   begin
      A (5) := 10;
   exception
      when Constraint_Error => Put_Line ("caught index");
   end;
end Catchindex;
