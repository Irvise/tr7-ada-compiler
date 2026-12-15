with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;

procedure Multiple_Object_Elaboration is
   pragma Assertion_Policy (Check);
   Bump : Integer := 0;

   function F return Integer is
   begin
      Bump := Bump + 1;
      return Bump;
   end F;

   type Rec (D : Integer) is record
      V : Integer;
   end record;

   type Mod16 is mod 16;

   I1, I2 : Integer range 0 .. F + 10 := F;
   R1, R2 : Rec := (F, F);

   type Even is range 0 .. 100 with Dynamic_Predicate => Even mod 2 = 0;
   E : Even := 2;
begin
   Put_Line (Integer'Image (I1) & Integer'Image (I2));
   Put_Line (Integer'Image (R1.D) & Integer'Image (R1.V)
             & Integer'Image (R2.D) & Integer'Image (R2.V));
   Put_Line (Integer'Image (Integer (Mod16'Modulus)));

   begin
      E := 3;
      Put_Line ("predicate-missed");
   exception
      when Assertion_Error =>
         Put_Line ("predicate-ok");
   end;

   begin
      pragma Assert (False);
      Put_Line ("assert-missed");
   exception
      when Assertion_Error =>
         Put_Line ("assert-ok");
   end;
end Multiple_Object_Elaboration;
