with Ada.Text_IO; use Ada.Text_IO;

procedure Discriminant_Null_Bounds is
   subtype Int is Integer range 1 .. 3;
   type A2 is array (Int range <>, Int range <>) of Integer;
   subtype DInt is Integer range 0 .. 10;
   type Rec (D, E : DInt := 1) is record
      U : A2 (1 .. D, E .. 3) := (1 .. D => (E .. 3 => 1));
   end record;
begin
   declare
      L : Rec (2, 2);
      K : Rec (0, 1);
      M : Rec (3, 4);
   begin
      Put_Line (Integer'Image (L.U'First (1)) & Integer'Image (L.U'Last (1)) &
                Integer'Image (L.U'First (2)) & Integer'Image (L.U'Last (2)));
      Put_Line (Integer'Image (K.U'First (1)) & Integer'Image (K.U'Last (1)) &
                Integer'Image (K.U'First (2)) & Integer'Image (K.U'Last (2)) &
                Integer'Image (K.U'Length (1)));
      Put_Line (Integer'Image (M.U'First (1)) & Integer'Image (M.U'Last (1)) &
                Integer'Image (M.U'First (2)) & Integer'Image (M.U'Last (2)) &
                Integer'Image (M.U'Length (1)) & Integer'Image (M.U'Length (2)));
   end;
end Discriminant_Null_Bounds;
