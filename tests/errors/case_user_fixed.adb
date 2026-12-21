procedure Case_User_Fixed is
   type F is delta 0.1 range -1.0 .. 1.0;
   X : F := 1.0;
begin
   case X is
      when 1.0 => null;
      when others => null;
   end case;
end Case_User_Fixed;
