with Ada.Text_IO; use Ada.Text_IO;
procedure Ifexpr is
   X : Integer := 5;
begin
   Put_Line (Integer'Image ((if X > 0 then 10 else 20)));
   Put_Line (Integer'Image ((if X < 0 then 10 else 20)));
end Ifexpr;
