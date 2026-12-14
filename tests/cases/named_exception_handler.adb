with Ada.Exceptions; use Ada.Exceptions;
with Ada.Text_IO; use Ada.Text_IO;

procedure Named_Exception_Handler is
begin
   begin
      raise Program_Error with "named handler";
   exception
      when E : Program_Error =>
         Put_Line (Exception_Message (E));
         Put_Line (Boolean'Image (Exception_Name (E)'Length > 0));
   end;

   begin
      raise Constraint_Error;
   exception
      when E : others =>
         Put_Line (Boolean'Image (Exception_Name (E) =
                                  Exception_Name (E)));
   end;
end Named_Exception_Handler;
