with Ada.Text_IO; use Ada.Text_IO;
with Pkg;
use Pkg;

procedure Main is
   V : Vec;
begin
   Fill (V, 20);
   Put_Line (Integer'Image (Sum (V)));
   Put_Line (Integer'Image (Counter));
end Main;
