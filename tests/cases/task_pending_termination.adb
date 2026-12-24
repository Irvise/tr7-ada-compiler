with Ada.Text_IO; use Ada.Text_IO;
procedure Task_Pending_Termination is
   Count : Integer := 0;
   task T is
      entry E;
   end T;
   task body T is
   begin
      delay 0.02;
   end T;
   task C is
   end C;
   task body C is
   begin
      T.E;
      Put_Line ("NO ERROR");
   exception
      when Tasking_Error =>
         Count := Count + 1;
         Put_Line ("TASKING_ERROR");
   end C;
begin
   delay 0.1;
   Put_Line ("COUNT=" & Integer'Image (Count));
end Task_Pending_Termination;
