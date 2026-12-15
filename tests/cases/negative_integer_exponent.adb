with Ada.Text_IO; use Ada.Text_IO;
with System; use System;

procedure Negative_Integer_Exponent is
   N : Integer := -1;
   B : Boolean;
begin
   Put_Line (Boolean'Image (Max_Digits > 0));
   begin
      B := (1 ** N) = 1;
      Put_Line ("no-ce" & Boolean'Image (B));
   exception
      when Constraint_Error =>
         Put_Line ("ce");
   end;
end Negative_Integer_Exponent;
