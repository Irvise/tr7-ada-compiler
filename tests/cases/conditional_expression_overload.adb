with Ada.Text_IO; use Ada.Text_IO;

procedure Conditional_Expression_Overload is
   type Base is (Bin, Oct, Dec, Hex);
   type Month is (Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec);
   type Employee is (Jan, Jen, Jim, Tim, Tom);
   A_Month : Month := Aug;
   Sel : Natural := 0;

   procedure Hide (V : Base; Which : Base) is
   begin
      Put_Line ("Base");
   end Hide;

   procedure Hide (V : Employee; Which : Base) is
   begin
      Put_Line ("Employee");
   end Hide;

   procedure Hide (V : Month; Which : Base) is
   begin
      Put_Line ("Month" & Boolean'Image (V = A_Month));
   end Hide;
begin
   Hide ((if Sel < 1 then Jan
          elsif Sel in 1 .. 8 then A_Month
          else Apr), Which => Bin);
   Hide ((case Sel is
             when 0 => Oct,
             when 1 .. 8 => Mar,
             when others => A_Month), Which => Oct);
   Hide ((if Sel < 1 then Jan
          elsif Sel in 1 .. 8 then Oct
          else Dec), Which => Dec);
   Hide ((case Sel is
             when 0 => Jan,
             when 1 .. 8 => Oct,
             when others => Dec), Which => Hex);
end Conditional_Expression_Overload;
