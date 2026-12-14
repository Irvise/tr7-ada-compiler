with Ada.Text_IO; use Ada.Text_IO;

procedure Select_Family is

   task T is
      entry E (N : in Integer; X : in out Integer);
      entry F (1 .. 3) (X : in out Integer);
   end T;

   task body T is
   begin
      loop
         select
            accept E (N : in Integer; X : in out Integer) do
               X := X + N;
            end E;
         or
            accept F (2) (X : in out Integer) do
               X := X + 2;
            end F;
         or
            terminate;
         end select;
      end loop;
   end T;

   V : Integer := 1;

begin
   T.E (3, V);
   Put_Line (Integer'Image (V));
   T.F (2) (V);
   Put_Line (Integer'Image (V));
end Select_Family;
