procedure Overlapping_Case_Choice is
   X : Integer := 2;
begin
   case X is
      when 1 .. 3 => null;
      when 3 .. 5 => null;
      when others => null;
   end case;
end Overlapping_Case_Choice;
