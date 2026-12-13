with Ada.Text_IO; use Ada.Text_IO;
procedure Loop_variable is
begin
   for I in 1 .. 2 loop
      I := 10;
      Put_Line (Integer'Image (I));
   end loop;
end Loop_variable;
