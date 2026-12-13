with Ada.Text_IO; use Ada.Text_IO;
procedure Charenum is
   type E is (A, 'B', C);
begin
   Put_Line (E'Image (A));
   Put_Line (E'Image ('B'));
   Put_Line (E'Image (C));
   for X in E loop Put_Line (E'Image (X)); end loop;
end Charenum;
