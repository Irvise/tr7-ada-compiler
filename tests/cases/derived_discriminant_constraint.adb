with Ada.Text_IO; use Ada.Text_IO;

procedure Derived_Discriminant_Constraint is
   subtype Int is Integer range 0 .. 10;

   type Rec (D : Int := 0) is record
      I : Integer;
   end record;

   type Arr is array (Int range <>) of Integer;
begin
   begin
      declare
         type Bad is new Rec (11);
         X : Bad;
      begin
         Put_Line ("bad-rec");
      end;
   exception
      when Constraint_Error =>
         Put_Line ("rec-ce");
   end;

   begin
      declare
         type Bad_Arr is access Arr (0 .. 11);
         X : Bad_Arr;
      begin
         Put_Line ("bad-arr");
      end;
   exception
      when Constraint_Error =>
         Put_Line ("arr-ce");
   end;
end Derived_Discriminant_Constraint;
