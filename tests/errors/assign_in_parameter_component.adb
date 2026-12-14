procedure Assign_In_Parameter_Component is
   type R is record X : Integer; end record;
   procedure P (V : in R) is
   begin
      V.X := 3;
   end P;
   R1 : R := (X => 1);
begin
   P (R1);
end Assign_In_Parameter_Component;
