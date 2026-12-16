with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Long_Elementary_Functions;
with Ada.Numerics.Long_Long_Elementary_Functions;

procedure Float_Attributes_Long_Functions is
   use type Long_Float;
   use type Long_Long_Float;
   X : Long_Float := 5.88;
   Y : Long_Float := 9.0;
   Z : Long_Float;
begin
   Put_Line (Integer'Image (Long_Float'Digits));
   Put_Line (Integer'Image (Long_Float'Model_Mantissa));
   Put_Line (Integer'Image (Long_Float'Machine_Mantissa));
   Put_Line (Integer'Image (Long_Float'Mantissa));
   Put_Line (Integer'Image (Long_Float'Machine_Radix));
   Put_Line (Integer'Image (Long_Float'Machine_EMax));
   Put_Line (Integer'Image (Long_Float'Machine_EMin));
   Put_Line (Integer'Image (Long_Float'Model_EMin));
   Put_Line (Boolean'Image (Long_Float'Model_Epsilon = 2.0 ** (-52)));
   Put_Line (Boolean'Image (Long_Float'Model_Small > 0.0 and then
                            Long_Float'Model_Small < 1.0E-300));
   Put_Line (Boolean'Image (Long_Float'Safe_Last > 1.0E300));
   Put_Line (Boolean'Image (Long_Float'Denorm));
   Put_Line (Boolean'Image (Long_Float'Machine_Rounds));
   Put_Line (Boolean'Image (Long_Float'Machine_Overflows));
   Put_Line (Boolean'Image (Long_Float'Signed_Zeros));

   Put_Line (Integer'Image (Long_Float'Exponent (0.5)));
   Put_Line (Boolean'Image (Long_Float'Fraction (0.5) = 0.5));
   Put_Line (Boolean'Image (Long_Float'Compose (0.5, 3) = 4.0));
   Put_Line (Boolean'Image (Long_Float'Scaling (0.5, 2) = 2.0));
   Put_Line (Boolean'Image (Long_Float'Floor (2.9) = 2.0));
   Put_Line (Boolean'Image (Long_Float'Ceiling (2.1) = 3.0));
   Put_Line (Boolean'Image (Long_Float'Rounding (2.5) = 3.0));
   Put_Line (Boolean'Image (Long_Float'Unbiased_Rounding (2.5) = 2.0));
   Put_Line (Boolean'Image (Long_Float'Truncation (-2.9) = -2.0));
   Put_Line (Boolean'Image (Long_Float'Remainder (9.0, 2.0) = 1.0));
   Put_Line (Boolean'Image (Long_Float'Copy_Sign (5.0, -2.0) = -5.0));
   Z := Long_Float'Leading_Part (X, 2);
   Put_Line (Boolean'Image (Z = 4.0));
   Put_Line (Boolean'Image (Long_Float'Adjacent (X, X) = X));
   Put_Line (Boolean'Image (Long_Float'Machine (X) = X));

   Put_Line (Boolean'Image (
      Ada.Numerics.Long_Elementary_Functions.Sqrt (9.0) = 3.0));
   Put_Line (Boolean'Image (
      abs (Ada.Numerics.Long_Elementary_Functions.Exp (0.0) - 1.0) < 1.0E-12));
   Put_Line (Boolean'Image (
      abs (Ada.Numerics.Long_Elementary_Functions.Sin (0.0)) < 1.0E-12));
   Put_Line (Boolean'Image (
      Ada.Numerics.Long_Long_Elementary_Functions.Sqrt (16.0) = 4.0));
   Put_Line (Boolean'Image (
      Ada.Numerics.Long_Long_Elementary_Functions.Exp (0.0) = 1.0));
end Float_Attributes_Long_Functions;
