procedure Assign_In_Parameter is
   procedure P (X : in Integer) is
   begin
      X := 3;
   end P;
begin
   P (1);
end Assign_In_Parameter;
