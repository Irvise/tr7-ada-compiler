with Ada.Text_IO; use Ada.Text_IO;

procedure Fixed_Small_Delta is
   type Base is delta 0.020 range -10.0 .. 10.0;
   subtype F is Base delta 0.25 range -2.0 .. 2.0;
   subtype G is Base delta 1.0 / 16 range -0.8125 .. 1.0;
   A : F := 0.0;
   B : G := 0.0;
   X : F;
begin
   A := F'Small;
   B := G'First;
   if A = F'Small and then G'Small = Base'Small then
      Put_Line ("small-inherited");
   else
      Put_Line ("small-wrong");
   end if;
   if (A - B) in 0.8125 .. 1.3125 then
      Put_Line ("membership-ok");
   else
      Put_Line ("membership-bad");
   end if;
   X := G'Last - F'Small;
   if X in 0.98 .. 1.0 then
      Put_Line ("assignment-ok");
   else
      Put_Line ("assignment-bad");
   end if;
   if F'Small = G'Small then
      Put_Line ("same-small");
   else
      Put_Line ("different-small");
   end if;
end Fixed_Small_Delta;
