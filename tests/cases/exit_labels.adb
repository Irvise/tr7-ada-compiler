with Ada.Text_IO; use Ada.Text_IO;
procedure Exit_Labels is
   function Clamp (X : Integer) return Integer is
   begin
      if X < 0 then
         return 0;
      end if;
      return X;
   end Clamp;
   Total : Integer := 0;
begin
   Outer : for I in 1 .. 3 loop
      Inner : loop
         Total := Total + I;
         exit Inner when I = 1;
         exit Outer when I = 2;
      end loop Inner;
   end loop Outer;
   Put_Line (Integer'Image (Total));
   Put_Line (Integer'Image (Clamp (-5)));
   Put_Line (Integer'Image (Clamp (7)));
end Exit_Labels;
