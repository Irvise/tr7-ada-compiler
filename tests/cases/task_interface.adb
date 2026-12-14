with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Interface is

   type Stopper is task interface;
   procedure Stop (X : in out Stopper) is abstract;

   task type Worker is new Stopper with
      entry Stop;
   end Worker;

   task body Worker is
   begin
      accept Stop;
   end Worker;

   W : Worker;

begin
   Put_Line (Boolean'Image (W'Callable));
   W.Stop;
   delay 0.01;
   Put_Line (Boolean'Image (W'Terminated));
end Task_Interface;
