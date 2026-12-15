with Ada.Text_IO; use Ada.Text_IO;
procedure Task_Family_Range is
   task T is
      entry F (1 .. 3) (X : in out Integer);
   end T;
   task body T is
   begin
      accept F (2) (X : in out Integer) do
         X := X + 2;
      end F;
   end T;
   V : Integer := 1;
begin
   T.F (2) (V);
   Put_Line (Integer'Image (V));
   begin
      T.F (4) (V);
      Put_Line ("missing");
   exception
      when Constraint_Error => Put_Line ("constraint-error");
      when Tasking_Error => Put_Line ("tasking-error");
   end;
end Task_Family_Range;
