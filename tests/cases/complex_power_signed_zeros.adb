with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics;
with Ada.Numerics.Generic_Complex_Types;
with Ada.Numerics.Generic_Complex_Elementary_Functions;

procedure Complex_Power_Signed_Zeros is
   type Real_Type is new Float;
   package CP is new Ada.Numerics.Generic_Complex_Types (Real_Type);
   package CEF is new Ada.Numerics.Generic_Complex_Elementary_Functions (CP);
   use CP, CEF;
   use type CP.Complex;

   Z : Complex := Compose_From_Cartesian (5.0, 3.0);
   W : Complex := Compose_From_Cartesian (0.0, 0.0);
   N : Complex := Compose_From_Cartesian (-4.0, 2.0);
   One : Complex := Compose_From_Cartesian (1.0, 0.0);

   function Near (A, B : Complex) return Boolean is
      function Near_Real (X, Y : Real_Type) return Boolean is
      begin
         return abs (X - Y) <= 0.0001 * (1.0 + abs Y);
      end Near_Real;
   begin
      return Near_Real (A.Re, B.Re) and then Near_Real (A.Im, B.Im);
   end Near;
begin
   if Real_Type'Signed_Zeros or not Real_Type'Signed_Zeros then
      Put_Line ("signed-zeros-boolean");
   end if;

   Put_Line (Boolean'Image ("**" (Left => Z, Right => W) = One));
   Put_Line (Boolean'Image (Near ("**" (Z, N), CEF."**" (Z, N))));
   Put_Line (Boolean'Image (Near ("**" (Z, 2), CP."**" (Z, 2))));
end Complex_Power_Signed_Zeros;
