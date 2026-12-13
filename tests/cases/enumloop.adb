with Ada.Text_IO; use Ada.Text_IO;
procedure Enumloop is
   type Color is (Red, Green, Blue);
begin
   for C in Color loop
      Put_Line (Color'Image (C));
   end loop;
   for C in reverse Color'Range loop
      Put_Line (Color'Image (C));
   end loop;
end Enumloop;
