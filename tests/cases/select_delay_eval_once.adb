with Ada.Text_IO; use Ada.Text_IO;
procedure Select_Delay_Eval_Once is
   D_Count : Integer := 0;
   function D return Duration is
   begin
      D_Count := D_Count + 1;
      return 0.0;
   end D;
   task T is
      entry E;
      entry F;
   end T;
   task body T is
   begin
      accept F;
   end T;
begin
   select
      T.E;
   or
      delay D;
      Put_Line ("TIMEOUT");
   end select;
   Put_Line ("DCOUNT=" & Integer'Image (D_Count));
   T.F;
end Select_Delay_Eval_Once;
