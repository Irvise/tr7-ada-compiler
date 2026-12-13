with Ada.Text_IO; use Ada.Text_IO;
procedure Loops is
   type Vec is array (1 .. 3) of Integer;
   V : Vec := (0, 0, 0);
   I : Integer := 1;
   Total : Integer := 0;
begin
   while I <= 3 loop
      V (I) := I * 2;
      I := I + 1;
   end loop;
   for J in V'Range loop
      Total := Total + V (J);
   end loop;
   Put_Line (Integer'Image (Total));
   loop
      I := I - 1;
      exit when I = 0;
   end loop;
   Put_Line (Integer'Image (I));
   declare
      K : constant Integer := 99;
   begin
      Put_Line (Integer'Image (K));
   end;
end Loops;
