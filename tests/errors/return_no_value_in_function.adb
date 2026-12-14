procedure Return_No_Value_In_Function is
   function F (X : Integer) return Integer is
   begin
      if X > 0 then
         return;
      end if;
      return X;
   end F;
   Y : Integer := 0;
begin
   Y := F (Y);
end Return_No_Value_In_Function;
