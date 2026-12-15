with Ada.Text_IO; use Ada.Text_IO;

procedure Aggregate_Eval_Bounds is
   type Arr1 is array (1 .. 10) of Integer;
   C : Integer := 0;
   function Calc (X : Integer) return Integer is
   begin
      C := C + 1;
      return X;
   end Calc;
   A : Arr1;

   type Str_Arr is array (1 .. 2) of String (3 .. 5);
   SA : Str_Arr;
   type Rec is record
      S : String (3 .. 5);
   end record;
   R : Rec;

   type UA is array (Positive range <>) of Integer;
   Base : UA (1 .. 10) := (others => 12);
   V : UA := Base (2 .. 6);

   subtype ST is Integer range 4 .. 8;
   type Base2 is array (ST range <>, ST range <>) of Integer;
   subtype T is Base2 (5 .. 7, 5 .. 7);
   X : T := (others => (others => 0));
begin
   A := Arr1'(4 .. 5 => Calc (2), 6 .. 8 => Calc (4), others => 5);
   Put_Line (Integer'Image (C) & "," & Integer'Image (A (4)) & "," &
             Integer'Image (A (8)) & "," & Integer'Image (A (1)));

   SA := (1 .. 2 => "ABC");
   Put_Line (Integer'Image (SA (1)'First) & "," &
             Integer'Image (SA (1)'Last) & "," & SA (2));

   R := (S => "ABC");
   Put_Line (Integer'Image (R.S'First) & "," &
             Integer'Image (R.S'Last) & "," & R.S);

   V := (2, 3, others => 0);
   Put_Line (Integer'Image (V'First) & "," & Integer'Image (V'Last) & "," &
             Integer'Image (V (2)) & "," & Integer'Image (V (6)));
   V := (3 => 7, others => 1);
   Put_Line (Integer'Image (V'First) & "," & Integer'Image (V'Last) & "," &
             Integer'Image (V (3)) & "," & Integer'Image (V (6)));

   X := (6 .. 8 => (4 .. 6 => 0));
   Put_Line (Integer'Image (X (5, 5)) & "," & Integer'Image (X (7, 7)));
   Put_Line (Boolean'Image (X /= (6 .. 8 => (4 .. 6 => 0))));
end Aggregate_Eval_Bounds;
