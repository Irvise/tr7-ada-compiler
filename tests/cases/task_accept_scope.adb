with Ada.Text_IO; use Ada.Text_IO;
procedure Task_Accept_Scope is
   task T is
      entry E (X : in out Integer);
      entry F (R : out Integer);
   end T;
   task body T is
      X : Integer := 100;
   begin
      accept E (X : in out Integer) do
         X := X + 1;
      end E;
      accept F (R : out Integer) do
         R := X;
      end F;
   end T;
   V : Integer := 5;
   L : Integer := 0;
begin
   T.E (V);
   T.F (L);
   Put_Line ("caller=" & Integer'Image (V));
   Put_Line ("local=" & Integer'Image (L));
end Task_Accept_Scope;
