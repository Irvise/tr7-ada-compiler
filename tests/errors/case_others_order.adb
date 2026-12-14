procedure Case_Others_Order is
   X : Integer := 1;
begin
   case X is
      when others => null;
      when 1 => null;
   end case;
end Case_Others_Order;
