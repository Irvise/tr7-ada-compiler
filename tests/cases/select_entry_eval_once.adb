with Ada.Text_IO; use Ada.Text_IO;
procedure Select_Entry_Eval_Once is
   Count : Integer := 0;
   function Inc return Integer is
   begin
      Count := Count + 1;
      return 5;
   end Inc;
   task T is
      entry E (X : Integer);
      entry First;
      entry Other;
   end T;
   task body T is
   begin
      accept E (X : Integer) do
         Put_Line ("X=" & Integer'Image (X));
      end E;
      accept First;
      accept Other;
   end T;
begin
   select
      T.E (Inc);
   or
      delay 1.0;
   end select;
   Put_Line ("COUNT=" & Integer'Image (Count));
   T.First;
   delay 0.01;
   select
      T.E (Inc);
   else
      Put_Line ("ELSE");
   end select;
   Put_Line ("COUNT2=" & Integer'Image (Count));
   T.Other;
end Select_Entry_Eval_Once;
