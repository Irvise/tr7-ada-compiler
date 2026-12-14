with Ada.Text_IO; use Ada.Text_IO;
procedure Case_Ranges is
   X : Integer := 5;
begin
   case X is
      when 1 .. 3 => Put_Line ("low");
      when 4 | 5 .. 7 => Put_Line ("middle");
      when others => Put_Line ("other");
   end case;
end Case_Ranges;
