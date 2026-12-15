with Ada.Text_IO; use Ada.Text_IO;
procedure Entry_Queue is
   Done : Boolean := False;
   task T is
      entry E;
      entry F;
   end T;
   task body T is
   begin
      accept E do
         Put_Line ("E");
      end E;
      accept F do
         Put_Line ("F");
      end F;
   end T;
   task C is
   end C;
   task body C is
   begin
      T.F;
      Done := True;
   end C;
begin
   delay 0.01;
   T.E;
   delay 0.01;
   Put_Line (Boolean'Image (Done));
end Entry_Queue;
