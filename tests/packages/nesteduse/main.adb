with Ada.Text_IO; use Ada.Text_IO;
with P;
procedure Main is
begin
   declare
      use P;
   begin
      Put_Line (Integer'Image (Counter));
   end;
end Main;
