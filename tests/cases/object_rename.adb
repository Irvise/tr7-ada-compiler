with Ada.Text_IO; use Ada.Text_IO;

procedure Object_Rename is
   X : Integer := 1;
   R : Integer renames X;
   A : array (1 .. 2) of Integer := (1, 2);
   E : Integer renames A (2);
begin
   R := 5;
   Put_Line (Integer'Image (X));
   E := E + 3;
   Put_Line (Integer'Image (A (2)));
end Object_Rename;
