with Ada.Text_IO; use Ada.Text_IO;

procedure Operator_Unary_Float is
   type USR is digits 5;
   F1 : USR := 1.0;
   F2 : USR := 2.0;
   F5 : USR := 5.0;

   function "AND" (L, R : USR) return USR is
   begin
      return 4.5;
   end "AND";

   function ">=" (L, R : USR) return USR is
   begin
      return 5.5;
   end ">=";

   function "+" (L, R : USR) return USR is
   begin
      return 6.5;
   end "+";

   function "-" (R : USR) return USR is
   begin
      return 7.5;
   end "-";

   function "/" (L, R : USR) return USR is
   begin
      return 8.5;
   end "/";

   function "**" (L, R : USR) return USR is
   begin
      return 9.5;
   end "**";
begin
   if +F5 - F2 * F1 ** 2 /= 3.0 then
      Put_Line ("bad-plus-minus");
   else
      Put_Line ("ok-plus-minus");
   end if;

   if - F2 * F2 ** 3.0 /= 7.5 then
      Put_Line ("bad-unary-minus");
   else
      Put_Line ("ok-unary-minus");
   end if;

   if (F1 AND F2 >= F1 + F5 / F5 ** 3) /= 4.5 then
      Put_Line ("bad-and");
   else
      Put_Line ("ok-and");
   end if;
end Operator_Unary_Float;
