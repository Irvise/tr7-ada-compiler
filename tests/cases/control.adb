with Ada.Text_IO; use Ada.Text_IO;

procedure Control is
   type Vec is array (1 .. 4) of Integer;
   V : Vec := (4, 3, 2, 1);
   X : Integer := 2;
   B : Boolean := False;
begin
   if X < 2 then
      Put_Line ("small");
   elsif X < 5 then
      Put_Line ("medium");
   else
      Put_Line ("large");
   end if;
   B := not B xor True;
   Put_Line (Boolean'Image (B));
   V (1) := V (1) + V (2);
   Put_Line (Integer'Image (V (1)));
   for I in V'Range loop
      Put_Line (Integer'Image (V (I)));
   end loop;
   New_Line;
   Put_Line ("done");
end Control;
