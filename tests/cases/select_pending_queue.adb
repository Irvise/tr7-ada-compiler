with Ada.Text_IO; use Ada.Text_IO;
procedure Select_Pending_Queue is
   Done : Boolean := False;
   task T is
      entry E;
      entry F;
   end T;
   task body T is
   begin
      select
         accept E do
            Put_Line ("E");
         end E;
      or
         terminate;
      end select;
      select
         accept F do
            Put_Line ("F");
         end F;
      or
         terminate;
      end select;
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
end Select_Pending_Queue;
