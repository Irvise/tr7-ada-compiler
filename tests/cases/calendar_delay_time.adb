with Ada.Text_IO; use Ada.Text_IO;
with Ada.Calendar; use Ada.Calendar;
procedure Calendar_Delay_Time is
   A, B : Time;
   D : Duration;
begin
   A := Time_Of (1984, 8, 13, 0.0);
   B := A + 1.0;
   D := B - A;
   if D /= 1.0 then
      Put_Line ("bad arithmetic");
   else
      Put_Line ("ok arithmetic");
   end if;
   A := Clock;
   delay 0.05;
   B := Clock;
   if B - A < 0.05 then
      Put_Line ("bad delay");
   else
      Put_Line ("ok delay");
   end if;
end Calendar_Delay_Time;
