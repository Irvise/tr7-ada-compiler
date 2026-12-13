with Ada.Text_IO; use Ada.Text_IO;
with Pkg;

procedure Main is
   V : Pkg.Vec;
   P : Pkg.Pair;
begin
   Pkg.Fill (V, 10);
   Put_Line (Integer'Image (Pkg.Sum (V)));
   Put_Line (Integer'Image (Pkg.Counter));
   P := Pkg.Make (3, 4);
   Put_Line (Integer'Image (P.X) & "," & Integer'Image (P.Y));
end Main;
