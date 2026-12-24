with Ada.Text_IO; use Ada.Text_IO;
procedure Entry_Fifo_Queue is
   task Q is
      entry E (N : Natural);
   end Q;
   task type Caller is
      entry Go (N : Natural);
   end Caller;
   C1 : Caller;
   C2 : Caller;
   task body Caller is
      V : Natural;
   begin
      accept Go (N : Natural) do
         V := N;
      end Go;
      Q.E (V);
   end Caller;
   task body Q is
   begin
      delay 0.05;
      accept E (N : Natural) do
         Put_Line ("A" & Natural'Image (N));
      end E;
      accept E (N : Natural) do
         Put_Line ("B" & Natural'Image (N));
      end E;
   end Q;
begin
   C1.Go (1);
   C2.Go (2);
   delay 0.1;
end Entry_Fifo_Queue;
