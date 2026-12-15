procedure Generic_Subprogram_Actual_Mismatch is
   function Wrong (X : Float) return Integer is
   begin
      return Integer (X);
   end Wrong;

   generic
      with function F (X : Integer) return Integer;
   procedure P;

   procedure P is
   begin
      null;
   end P;

   procedure Inst is new P (Wrong);
begin
   Inst;
end Generic_Subprogram_Actual_Mismatch;
