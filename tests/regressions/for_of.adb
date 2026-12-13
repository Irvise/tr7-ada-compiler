with Ada.Text_IO; use Ada.Text_IO;
procedure Forof is
   type V is array (1 .. 3) of Integer;
   A : V := (10, 20, 30);
   S : String := "hi";
begin
   for X of A loop
      Put_Line (Integer'Image (X));
   end loop;
   for C of S loop
      Put_Line (Character'Image (C));
   end loop;
end Forof;
