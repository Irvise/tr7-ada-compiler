with Ada.Text_IO; use Ada.Text_IO;
procedure Namedagg is
   type V is array (1 .. 4) of Integer;
   A : V := (2 => 5, others => 9);
begin
   for I in A'Range loop Put_Line (Integer'Image (A (I))); end loop;
end Namedagg;
