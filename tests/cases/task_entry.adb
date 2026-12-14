with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Entry is

   task T is
      entry E (X : in out Integer);
   end T;

   task body T is
   begin
      accept E (X : in out Integer) do
         X := X + 1;
      end E;
   end T;

   V : Integer := 5;

begin
   T.E (V);
   Put_Line (Integer'Image (V));
end Task_Entry;
