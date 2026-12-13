with Ada.Text_IO; use Ada.Text_IO;
procedure Boolean_ranges is
   type Color is (Red, Green, Blue);
begin
   Put_Line (Color'Image (Color'First));
   Put_Line (Color'Image (Color'Last));
   Put_Line (Boolean'Image (Boolean'First));
   Put_Line (Boolean'Image (Boolean'Last));
   for B in Boolean loop
      Put_Line (Boolean'Image (B));
   end loop;
   for C in Character range 'a' .. 'c' loop
      Put_Line (Character'Image (C));
   end loop;
end Boolean_ranges;
