package body Pkg is
   procedure Fill (V : out Vec; Start : Integer) is
   begin
      for I in V'Range loop
         V (I) := Start + I;
      end loop;
   end Fill;

   function Sum (V : Vec) return Integer is
      Total : Integer := 0;
   begin
      for I in V'Range loop
         Total := Total + V (I);
      end loop;
      return Total;
   end Sum;

   function Make (A, B : Integer) return Pair is
   begin
      return (X => A, Y => B);
   end Make;
begin
   Counter := Counter + 5;
end Pkg;
