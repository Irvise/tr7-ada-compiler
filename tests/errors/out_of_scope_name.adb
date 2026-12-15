procedure Out_Of_Scope_Name is
   procedure Inner is
      Hidden : Integer := 1;
   begin
      null;
   end Inner;
   X : Integer := Hidden;
begin
   Inner;
end Out_Of_Scope_Name;
