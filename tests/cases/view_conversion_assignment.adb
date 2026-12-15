with Ada.Text_IO; use Ada.Text_IO;

procedure View_Conversion_Assignment is
   package P is
      type Root is tagged record
         A : Integer := 0;
      end record;
      type Child is new Root with record
         B : String (1 .. 5) := "Hello";
      end record;
      type Grandchild is new Child with record
         C : String (1 .. 5) := "World";
      end record;
   end P;

   R : P.Root := (A => 0);
   C : P.Child := (A => 0, B => "Hello");
   G : P.Grandchild := (A => 0, B => "Hello", C => "World");
   CW : P.Root'Class := G;
   CWR : P.Root'Class := R;
begin
   P.Root (G) := (A => 7);
   Put_Line (Integer'Image (G.A) & " " & G.B & " " & G.C);
   P.Child (C) := (A => 8, B => "Earth");
   Put_Line (Integer'Image (C.A) & " " & C.B);
   P.Root (CW) := (A => 9);
   Put_Line (Integer'Image (CW.A) & " " & P.Child (CW).B & " " & P.Grandchild (CW).C);
   begin
      P.Child (CWR) := (A => 1, B => "xxxxx");
      Put_Line ("bad");
   exception
      when Constraint_Error => Put_Line ("tag-error");
   end;
end View_Conversion_Assignment;
