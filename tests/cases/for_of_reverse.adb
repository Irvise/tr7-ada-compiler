with Ada.Text_IO; use Ada.Text_IO;

procedure For_Of_Reverse is
   type Arr is array (1 .. 4) of Integer;
   A : Arr := (10, 20, 30, 40);
   Sum : Integer := 0;
begin
   for X of reverse A loop
      Put_Line (Integer'Image (X));
   end loop;
   for X of A loop
      X := X + 1;
      Sum := Sum + X;
   end loop;
   Put_Line (Integer'Image (Sum));
   Put_Line (Integer'Image (A (1)) & Integer'Image (A (4)));
end For_Of_Reverse;
