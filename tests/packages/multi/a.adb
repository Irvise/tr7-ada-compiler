package body A is
   function Double (X : T) return Integer is
   begin
      return Integer (X) * 2;
   end Double;
end A;
