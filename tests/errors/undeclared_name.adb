with Ada.Text_IO; use Ada.Text_IO;
procedure Undeclared_Name is
   X : Integer := 1;
begin
   X := Missing + 1;
   Put_Line (Integer'Image (X));
end Undeclared_Name;
