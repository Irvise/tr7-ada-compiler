procedure Duplicate_Param is
   function F (A : Integer; A : Float) return Integer is
   begin
      return 1;
   end F;
begin
   null;
end Duplicate_Param;
