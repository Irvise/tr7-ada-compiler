with Ada.Text_IO; use Ada.Text_IO;

procedure Standard_Exception_Shadow is
   Flow : Integer := 0;

   procedure Check is
      Constraint_Error : exception;
   begin
      raise Constraint_Error;
   exception
      when Standard.Constraint_Error =>
         Flow := 1000;
      when Constraint_Error =>
         Flow := Flow + 1;
         begin
            raise Standard.Constraint_Error;
         exception
            when Constraint_Error =>
               Flow := 1000;
            when Standard.Constraint_Error =>
               Flow := Flow + 10;
         end;
   end Check;
begin
   Check;
   Put_Line (Integer'Image (Flow));
end Standard_Exception_Shadow;
