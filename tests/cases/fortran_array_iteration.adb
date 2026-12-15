with Ada.Text_IO; use Ada.Text_IO;

procedure Fortran_Array_Iteration is
   type Grid is array (1 .. 2, 1 .. 3) of Integer
     with Convention => Fortran;
   G : Grid := ((1, 3, 5), (2, 4, 6));
   Sum : Integer := 0;
begin
   for V of G loop
      Put_Line (Integer'Image (V));
   end loop;
   for V of reverse G loop
      Sum := Sum * 10 + V;
   end loop;
   Put_Line (Integer'Image (Sum));
end Fortran_Array_Iteration;
