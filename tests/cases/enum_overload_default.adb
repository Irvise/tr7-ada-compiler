with Ada.Text_IO; use Ada.Text_IO;
procedure Enum_Overload_Default is
   type A is (None, One);
   type B is (None, Two);
   type R is record
      X : A := None;
      Y : B := None;
   end record;
   V : R;
begin
   Put_Line (Boolean'Image (V.X = A'First) & "," &
             Boolean'Image (V.Y = B'First));
end Enum_Overload_Default;
