with Ada.Text_IO; use Ada.Text_IO;

procedure Record_Component_Discriminants is
   type Rec (D : Integer := 0) is record
      Comp1 : Integer;
   end record;

   type Rec1 is record
      A : Rec (0);
   end record;

   type Rec3 (D3 : Integer := 0) is record
      C : Rec (D3);
   end record;

   V : Rec1;
   X : Rec3;
begin
   begin
      V := (A => (D => 1, Comp1 => 2));
      Put_Line ("no1");
   exception
      when Constraint_Error => Put_Line ("constraint1");
   end;

   begin
      V := (A => (D => 0, Comp1 => 7));
      Put_Line (Integer'Image (V.A.Comp1));
   exception
      when Constraint_Error => Put_Line ("unexpected");
   end;

   begin
      X := (D3 => 1, C => (D => 5, Comp1 => 2));
      Put_Line ("no3");
   exception
      when Constraint_Error => Put_Line ("constraint3");
   end;

   begin
      X := (D3 => 2, C => (D => 2, Comp1 => 9));
      Put_Line (Integer'Image (X.C.Comp1) & Integer'Image (X.D3));
   exception
      when Constraint_Error => Put_Line ("unexpected3");
   end;
end Record_Component_Discriminants;
