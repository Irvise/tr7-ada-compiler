with Ada.Text_IO; use Ada.Text_IO;
procedure Exceptions is
   My_Error : exception;
   procedure Inner is
   begin
      raise My_Error with "boom";
   end Inner;
   procedure Caught is
   begin
      Inner;
   exception
      when My_Error => Put_Line ("caught my_error");
      when others => Put_Line ("wrong handler");
   end Caught;
begin
   Caught;
   begin
      raise Constraint_Error;
   exception
      when Constraint_Error => Put_Line ("caught constraint");
   end;
   Put_Line ("done");
end Exceptions;
