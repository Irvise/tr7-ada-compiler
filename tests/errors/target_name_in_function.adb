procedure Target_Name_In_Function is
   function Get return Integer is
   begin
      return @ + 1;
   end Get;
   X : Integer := 6;
begin
   X := Get;
end Target_Name_In_Function;
