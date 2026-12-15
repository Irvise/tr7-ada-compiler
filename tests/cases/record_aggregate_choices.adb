with Ada.Text_IO; use Ada.Text_IO;

procedure Record_Aggregate_Choices is
   type T1 is array (1 .. 2) of Integer;
   type R1 is record
      A : T1;
      B : Integer;
      C : T1;
      D : Integer;
      E : Integer;
   end record;
   Cnt : Integer := 0;

   function Fun1 (A : T1) return T1 is
   begin
      Cnt := Cnt + 1;
      return A;
   end Fun1;

   function Fun2 (A : Integer) return Integer is
   begin
      Cnt := Cnt + 1;
      return A;
   end Fun2;

   type R2 is record
      A : Integer;
      B : Character;
      C : Boolean;
      D, E : Integer;
      F, G : String (1 .. 3);
      H, I : Boolean;
   end record;
   R : R2 := (3, 'x', True, D | E => 7, F | G => "ABC",
              H | I => False);

   X1 : R1 := (A | C => Fun1 ((-1, -2)), others => Fun2 (-3) + 1);
begin
   Put_Line (Integer'Image (Cnt));
   Put_Line (Integer'Image (X1.A (1)) & Integer'Image (X1.A (2)));
   Put_Line (Integer'Image (X1.C (1)) & Integer'Image (X1.C (2)));
   Put_Line (Integer'Image (X1.B) & Integer'Image (X1.D) &
             Integer'Image (X1.E));
   Put_Line (Integer'Image (R.A) & " " & R.B & " " &
             Boolean'Image (R.C) & Integer'Image (R.D) &
             Integer'Image (R.E) & " " & R.F & R.G & " " &
             Boolean'Image (R.H) & Boolean'Image (R.I));
end Record_Aggregate_Choices;
