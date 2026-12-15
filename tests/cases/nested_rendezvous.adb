with Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Rdv is
   task B is
      entry F (X : in out Integer);
   end B;
   task body B is
   begin
      accept F (X : in out Integer) do
         X := X * 2;
      end F;
   end B;
   task A is
      entry E (X : in out Integer);
   end A;
   task body A is
   begin
      accept E (X : in out Integer) do
         B.F (X);
         X := X + 1;
      end E;
   end A;
   V : Integer := 5;
begin
   A.E (V);
   Put_Line (Integer'Image (V));
end Nested_Rdv;
