with Ada.Text_IO; use Ada.Text_IO;
procedure Multi_Entry_Queue is
   D1 : Boolean := False;
   D2 : Boolean := False;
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
         Put_Line ("F1");
      end F;
      accept F do
         Put_Line ("F2");
      end F;
   end T;
   task C1 is end C1;
   task body C1 is
   begin
      T.F;
      D1 := True;
   end C1;
   task C2 is end C2;
   task body C2 is
   begin
      T.F;
      D2 := True;
   end C2;
begin
   delay 0.01;
   T.E;
   delay 0.01;
   delay 0.01;
   delay 0.01;
   Put_Line (Boolean'Image (D1 and then D2));
end Multi_Entry_Queue;
