with Ada.Numerics;
with Ada.Text_IO; use Ada.Text_IO;

procedure Exact_Named_Float_Constants is
   Pi : constant := Ada.Numerics.Pi;
   Half_Pi : constant := Pi / 2.0;
   Deg_To_Rad : constant := Half_Pi / 90.0;
   Left : constant := 11.25;
   Right : constant := (Pi / 3.0) * 1.2 * (15.0 / 96.0);
begin
   Put_Line (Boolean'Image (Deg_To_Rad * Left = Right));
   Put_Line (Float'Image (Float (Pi)));
end Exact_Named_Float_Constants;
