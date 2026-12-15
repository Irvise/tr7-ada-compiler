with Ada.Text_IO; use Ada.Text_IO;

procedure Function_Fallthrough is
   function No_Return return Integer is
   begin
      if False then
         return 1;
      end if;
   end No_Return;
begin
   begin
      declare
         X : constant Integer := No_Return;
      begin
         Put_Line ("unexpected" & Integer'Image (X));
      end;
   exception
      when Program_Error => Put_Line ("propagated-program-error");
   end;
end Function_Fallthrough;
