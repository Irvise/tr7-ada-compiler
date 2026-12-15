with Ada.Text_IO; use Ada.Text_IO;

procedure Target_Names is
   X : Integer := 10;

   type Rec is record
      A, B : Integer;
   end record;

   R : Rec := (A => 1, B => 2);
   Arr : array (1 .. 3) of Integer := (1, 2, 3);
begin
   X := @ + 5;
   X := @ * 2;

   R.A := @ + R.B;
   R.B := @ + 10;

   Arr (2) := @ * 10;
   Arr (1) := Arr (2) + @;
   Arr (3) := @ + Arr (1) + Arr (2);

   Put_Line (Integer'Image (X));
   Put_Line (Integer'Image (R.A) & Integer'Image (R.B));
   Put_Line (Integer'Image (Arr (1)) & Integer'Image (Arr (2))
             & Integer'Image (Arr (3)));
end Target_Names;
