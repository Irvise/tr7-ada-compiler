with Ada.Text_IO; use Ada.Text_IO;
procedure Select_Many_Yields is
   task T is
      entry E;
   end T;
   task body T is
   begin
      for I in 1 .. 40 loop
         delay 0.0;
      end loop;
      accept E;
   end T;
begin
   select
      T.E;
   or
      delay 5.0;
      Put_Line ("TIMED");
   end select;
   Put_Line ("DONE");
end Select_Many_Yields;
