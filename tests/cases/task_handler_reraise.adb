with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Handler_Reraise is
   task T;
   task body T is
   begin
      raise Constraint_Error;
   exception
      when Constraint_Error =>
         Put_Line ("HANDLED");
         raise;
   end T;
begin
   delay 0.01;
   Put_Line ("MAIN");
end Task_Handler_Reraise;
