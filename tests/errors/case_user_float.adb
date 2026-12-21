procedure Case_User_Float is
   type F is new Float;
   X : F := 1.0;
begin
   case X is
      when 1.0 => null;
      when others => null;
   end case;
end Case_User_Float;
