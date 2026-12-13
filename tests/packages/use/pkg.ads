package Pkg is
   type Vec is array (1 .. 3) of Integer;
   type Pair is record
      X, Y : Integer;
   end record;
   Counter : Integer := 100;
   procedure Fill (V : out Vec; Start : Integer);
   function Sum (V : Vec) return Integer;
   function Make (A, B : Integer) return Pair;
end Pkg;
