with Ada.Text_IO; use Ada.Text_IO;

procedure Return_Exception is
   subtype I2 is Integer range 1 .. 10;
   function F (X : Integer) return I2 is
   begin
      return X;
   exception
      when Constraint_Error => return 1;
   end F;
   function G (X : Integer) return I2 is
      Y : Integer := X;
   begin
      return Y;
   exception
      when Constraint_Error => return 2;
   end G;
begin
   Put_Line (Integer'Image (F (0)));
   Put_Line (Integer'Image (F (5)));
   Put_Line (Integer'Image (G (0)));
   Put_Line (Integer'Image (G (7)));
end Return_Exception;
