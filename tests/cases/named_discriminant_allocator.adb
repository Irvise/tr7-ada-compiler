with Ada.Text_IO; use Ada.Text_IO;

procedure Named_Discriminant_Allocator is
   type TB (A : Integer) is record
      B : Integer := 1;
   end record;
   type ATB is access TB;
   type ACTB is access TB (3);

   type UB (A : Integer := 2; B : Integer := 3) is record
      C : Integer := 4;
   end record;
   type AUB is access UB;

   V : ATB;
   W : ACTB;
   U : AUB;
begin
   V := new TB (A => 5);
   Put_Line (Integer'Image (V.A) & "," & Integer'Image (V.B));
   W := new TB (3);
   Put_Line (Integer'Image (W.A) & "," & Integer'Image (W.B));
   U := new UB;
   Put_Line (Integer'Image (U.A) & "," & Integer'Image (U.B) & "," &
             Integer'Image (U.C));
   begin
      W := new TB (4);
      Put_Line ("no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("ce");
   end;
end Named_Discriminant_Allocator;
