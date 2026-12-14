with Ada.Text_IO; use Ada.Text_IO;
procedure GotoTest is
   I : Integer := 0;
   Sum : Integer := 0;
begin
   <<again>>
   I := I + 1;
   if I < 3 then
      goto again;
   end if;
   Put_Line (Integer'Image (I));

   for J in 1 .. 4 loop
      if J = 2 then
         goto Continue;
      end if;
      Sum := Sum + J;
      <<Continue>>
   end loop;
   Put_Line (Integer'Image (Sum));

   I := 0;
   <<retry>>
   declare
      X : Integer := I;
   begin
      I := I + 1;
      if X < 2 then
         goto retry;
      end if;
   end;
   Put_Line (Integer'Image (I));

   I := 0;
   <<restart>>
   I := I + 1;
   loop
      if I = 4 then
         goto finished;
      end if;
      exit;
   end loop;
   goto restart;
   <<finished>>
   Put_Line (Integer'Image (I));
end GotoTest;
