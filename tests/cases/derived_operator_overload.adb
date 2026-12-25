with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Operator_Overload is
   type D is new Integer range -100 .. 100;
   function "+" (L, R : Integer) return Integer is
   begin
      return 100;
   end "+";
   function "+" (L, R : D) return D is
   begin
      return D (10 * Integer (L) - Integer (R));
   end "+";
   X : D := 3;
   Y : D;
begin
   Y := X + 1;
   Put_Line (Integer'Image (Integer (Y)));
   Y := X + X;
   Put_Line (Integer'Image (Integer (Y)));
end Derived_Operator_Overload;
