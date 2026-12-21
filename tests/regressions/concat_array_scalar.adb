with Ada.Text_IO; use Ada.Text_IO;

procedure Concat_Array_Scalar is
   type A is array (Integer range <>) of Float;
   X : A (1 .. 3) := (1.0, 2.0, 3.0);
   B : Boolean;
begin
   B := (X & 1.0) /= (1.0, 2.0, 3.0, 1.0);
   Put_Line (Boolean'Image (B));
end Concat_Array_Scalar;
