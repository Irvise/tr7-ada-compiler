with Ada.Text_IO; use Ada.Text_IO;

procedure Delta_Aggregates is
   type Rec is record
      A, B, C : Integer;
   end record;

   R : Rec := (A => 1, B => 2, C => 3);
   Arr : array (1 .. 4) of Integer := (10, 20, 30, 40);
   S : String := "abcd";
begin
   R := (R with delta A => 10, C => 30);
   Arr := (Arr with delta 2 => 200, 4 => 400);
   S := (S with delta 2 => 'X');

   Put_Line (Integer'Image (R.A) & Integer'Image (R.B)
             & Integer'Image (R.C));
   Put_Line (Integer'Image (Arr (1)) & Integer'Image (Arr (2))
             & Integer'Image (Arr (3)) & Integer'Image (Arr (4)));
   Put_Line (S);

   declare
      R2 : Rec := (R with delta B => 20, C => 7);
      A2 : array (1 .. 3) of Integer := (1, 2, 3);
   begin
      A2 := (A2 with delta 1 | 3 => 9);
      Put_Line (Integer'Image (R2.A) & Integer'Image (R2.B)
                & Integer'Image (R2.C));
      Put_Line (Integer'Image (A2 (1)) & Integer'Image (A2 (2))
                & Integer'Image (A2 (3)));
   end;
end Delta_Aggregates;
