with Ada.Text_IO; use Ada.Text_IO;

procedure Allocator_Array_Constraints is
   function Ident_Int (X : Integer) return Integer is (X);

   subtype Two is Integer range 1 .. 2;
   type UA is array (Integer range <>) of Integer;
   type TD is array (Two range <>) of Integer range 1 .. 7;
   type ATD is access TD;
   type ACA is access UA (3 .. 4);
   type ACA5 is access UA (1 .. 5);

   subtype CA2_6 is UA (2 .. 6);
   function Alloc (X : CA2_6) return ACA5 is
   begin
      return new CA2_6'(X);
   end Alloc;

   subtype ST1 is Integer range 10 .. 15;
   type T1 is array (ST1 range <>) of Integer;

   procedure Show_Bounds (A : T1; L, H : Integer) is
   begin
      Put_Line (Integer'Image (A'First) & "," &
                Integer'Image (A'Last) & "," &
                Boolean'Image (A'First = L and A'Last = H));
   end Show_Bounds;

   V : ACA;
   W : ACA5;
   VD : ATD;
begin
   V := new UA'(2 .. 3 => 3);
   Put_Line (Integer'Image (V (3)) & "," & Integer'Image (V (4)) & "," &
             Boolean'Image (V'First = 3 and V'Last = 4));

   W := Alloc ((2 .. 6 => 2));
   Put_Line (Integer'Image (W (1)) & "," & Integer'Image (W (5)) & "," &
             Boolean'Image (W'First = 1 and W'Last = 5));

   begin
      VD := new TD'(3, 4, 5);
      Put_Line ("no-td-ce");
   exception
      when Constraint_Error =>
         Put_Line ("td-ce");
   end;

   Show_Bounds ((5 .. Ident_Int (4) => -2), 5, Ident_Int (4));
   Show_Bounds ((Ident_Int (6) .. 3 => -2), 6, 3);
end Allocator_Array_Constraints;
