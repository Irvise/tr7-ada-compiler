with Ada.Text_IO; use Ada.Text_IO;
procedure Caserange is
   X : Integer := 2;
begin
   case X is
      when 1 .. 3 => Put_Line ("low");
      when others => Put_Line ("other");
   end case;
   Put_Line (Integer'Image (-2 ** 2));
   Put_Line (Integer'Image ((-2) ** 2));
end Caserange;
