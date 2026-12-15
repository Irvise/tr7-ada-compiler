with Ada.Text_IO; use Ada.Text_IO;
procedure Task_Completion is
   task T is
      entry E;
   end T;
   task body T is
   begin
      accept E;
      Put_Line ("task-tail");
   end T;
begin
   T.E;
   delay 0.01;
   Put_Line ("main-done");
end Task_Completion;
