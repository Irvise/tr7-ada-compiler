with Ada.Text_IO; use Ada.Text_IO;

procedure Qualified_Constrained_Array_Bounds is
   type Arr is array (Natural range <>) of Integer;
   subtype S is Arr (1 .. 2);
   A : Arr (5 .. 7) := (5, 6, 7);
   B : S;
begin
   begin
      B := S'(A'Range => 0);
      Put_Line ("bad");
   exception
      when Constraint_Error => Put_Line ("bounds-error");
   end;
   begin
      B := S'(10 .. 11 => 4);
      Put_Line ("bad2");
   exception
      when Constraint_Error => Put_Line ("bounds-error2");
   end;
   B := S'(1 .. 2 => 9);
   Put_Line (Integer'Image (B (1)) & Integer'Image (B (2)));
end Qualified_Constrained_Array_Bounds;
