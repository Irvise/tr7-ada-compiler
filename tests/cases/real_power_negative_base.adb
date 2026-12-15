with Ada.Text_IO; use Ada.Text_IO;

procedure Real_Power_Negative_Base is
   A : Float := -2.0;
   N : Integer := -1;
begin
   if A ** N = -0.5 then
      Put_Line ("neg-one-ok");
   else
      Put_Line ("neg-one-bad");
   end if;
   if A ** 2 = 4.0 then
      Put_Line ("square-ok");
   else
      Put_Line ("square-bad");
   end if;
end Real_Power_Negative_Base;
