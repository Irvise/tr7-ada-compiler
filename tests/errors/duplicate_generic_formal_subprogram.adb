procedure Duplicate_Generic_Formal_Subprogram is
   generic
      with function F (X : Integer) return Integer;
      with function F (X : Integer) return Integer;
   procedure P;
   procedure P is
   begin
      null;
   end P;
begin
   null;
end Duplicate_Generic_Formal_Subprogram;
