with Ada.Text_IO; use Ada.Text_IO;

procedure Factorial is
   function Fact (N : Integer) return Integer is
   begin
      if N <= 1 then
         return 1;
      else
         return N * Fact (N - 1);
      end if;
   end Fact;
begin
   for I in 1 .. 10 loop
      Put_Line (Integer'Image (Fact (I)));
   end loop;
end Factorial;
