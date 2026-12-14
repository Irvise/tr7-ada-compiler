procedure Duplicate_Exception_Choice is
begin
   raise Program_Error;
exception
   when Program_Error => null;
   when Program_Error => null;
end Duplicate_Exception_Choice;
