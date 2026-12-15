with Ada.Text_IO; use Ada.Text_IO;

procedure Array_Sliding_Discriminant_Assign is
   type Tab is array (Integer range <>) of Integer;
   A : Tab (1 .. 3) := (1, 2, 3);
   B : Tab (5 .. 7);

   type Day is (Mon, Tue, Wed, Thu, Fri, Sat, Sun);
   type Days is array (Day range <>) of Integer;
   subtype Week is Days (Mon .. Fri);
   V : Week;

   type Rec (D : Integer) is record
      X : Integer;
   end record;
   type Rec_Acc is access Rec;
   R : Rec_Acc := new Rec'(2, 5);
begin
   B := A;
   Put_Line (Integer'Image (B (5)) & "," & Integer'Image (B (6)) & "," &
             Integer'Image (B (7)));
   V := (Wed .. Fri => 0, Sat .. Sun => 1);
   Put_Line (Integer'Image (V (Mon)) & "," & Integer'Image (V (Wed)) & "," &
             Integer'Image (V (Fri)));
   begin
      R.all := (D => 3, X => 8);
      Put_Line ("disc-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("disc-ce");
   end;
   Put_Line (Integer'Image (R.D) & "," & Integer'Image (R.X));
end Array_Sliding_Discriminant_Assign;
