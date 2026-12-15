with Ada.Text_IO; use Ada.Text_IO;

procedure Null_Array_Assignment is
   type Arr is array (Integer range <>, Positive range <>) of Character;
   C : constant Arr (8 .. 9, -7 .. Integer'First) :=
      (8 .. 9 => (-7 .. Integer'First => 'A'));
   A : Arr (-1 .. 1, 4 .. 5) := (('A', 'B'), ('C', 'D'), ('E', 'F'));
   B : Arr (-1 .. 1, 4 .. 5);
begin
   B := A;
   Put_Line (Integer'Image (C'Length (1)) &
             Integer'Image (C'Length (2)));
   Put_Line (Integer'Image (B'Length (1)) & Integer'Image (B'Length (2)));
end Null_Array_Assignment;
