with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Block_Exit_Exception is
begin
   declare
      task T is
         entry E;
      end T;
      task body T is
      begin
         Accept E;
         raise Constraint_Error;
      exception
         when Constraint_Error => Put_Line ("caught");
      end T;
   begin
      T.E;
   end;
   Put_Line ("done");
end Task_Block_Exit_Exception;
