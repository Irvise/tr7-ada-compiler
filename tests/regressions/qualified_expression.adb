with Ada.Text_IO; use Ada.Text_IO;
procedure Qual is
   type E is (A, 'B', C);
   X : E := E'('B');
begin
   Put_Line (E'Image (E'(X)));
   Put_Line (E'Image (E'('B')));
end Qual;
