with Ada.Text_IO; use Ada.Text_IO;
procedure Charenumcmp is
   type E is (A, 'B', C);
   X : E := E'('B');
begin
   Put_Line (Boolean'Image (X = 'B'));
   Put_Line (Boolean'Image ('B' = X));
   Put_Line (Boolean'Image ('B' in E));
end Charenumcmp;
