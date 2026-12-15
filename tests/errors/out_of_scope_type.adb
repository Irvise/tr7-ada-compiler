procedure Out_Of_Scope_Type is
   procedure Inner is
      type Local_Int is range 1 .. 10;
   begin
      null;
   end Inner;
   X : Local_Int;
begin
   Inner;
end Out_Of_Scope_Type;
