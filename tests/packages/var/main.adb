with Ada.Text_IO; use Ada.Text_IO;
with P;
procedure Main is
begin
   P.Counter := 42;
   Put_Line (Integer'Image (P.Counter));
end Main;
