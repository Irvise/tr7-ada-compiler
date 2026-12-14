procedure Duplicate_Case_Choice is
   X : Integer := 1;
begin
   case X is
      when 1 => null;
      when 1 => null;
      when others => null;
   end case;
end Duplicate_Case_Choice;
