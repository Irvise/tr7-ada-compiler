with Ada.Text_IO; use Ada.Text_IO;

procedure Parameter_Composite_Bounds is
   type Arr is array (Integer range <>) of Integer;
   subtype Fixed_Arr is Arr (1 .. 3);
   A : Arr (1 .. 2) := (others => 0);

   type Rec (N : Integer := 0) is record
      S : String (1 .. N);
   end record;
   subtype Fixed_Rec is Rec (3);
   R : Rec (2) := (N => 2, S => "AA");

   procedure Take_Arr (X : IN OUT Fixed_Arr) is
   begin
      Put_Line ("arr-body");
   end Take_Arr;

   procedure Take_Rec (X : IN OUT Fixed_Rec) is
   begin
      Put_Line ("rec-body");
   end Take_Rec;
begin
   begin
      Take_Arr (A);
      Put_Line ("arr-no-exception");
   exception
      when Constraint_Error => Put_Line ("arr-constraint");
   end;

   begin
      Take_Rec (R);
      Put_Line ("rec-no-exception");
   exception
      when Constraint_Error => Put_Line ("rec-constraint");
   end;
end Parameter_Composite_Bounds;
