with Ada.Text_IO; use Ada.Text_IO;

procedure Classwide_View_Conversion is
   package P is
      type Root is tagged record
         A : Integer := 0;
      end record;
      procedure Op (X : in out Root);
      type Child is new Root with record
         B : String (1 .. 5) := "Hello";
      end record;
      procedure Op (X : in out Child);
      type Grandchild is new Child with record
         C : String (1 .. 5) := "World";
      end record;
      procedure Op (X : in out Grandchild);
   end P;
   package body P is
      procedure Op (X : in out Root) is
      begin
         X.A := 10;
      end Op;
      procedure Op (X : in out Child) is
      begin
         X.A := 20;
         X.B := "Earth";
      end Op;
      procedure Op (X : in out Grandchild) is
      begin
         Op (Child (X));
         X.C := "Orbit";
      end Op;
   end P;

   C : P.Child;
   G : P.Grandchild;
   R : P.Root;
   RWA : P.Root'Class := P.Grandchild'(0, "Hello", "World");
   RWR : P.Root'Class := R;
begin
   P.Op (P.Root'Class (C));
   Put_Line (Integer'Image (C.A) & " " & C.B);
   P.Op (P.Root'Class (G));
   Put_Line (Integer'Image (G.A) & " " & G.B & " " & G.C);
   RWA := P.Root'Class (G);
   P.Op (RWA);
   Put_Line (Integer'Image (RWA.A));
   begin
      P.Op (P.Child'Class (RWR));
      Put_Line ("bad");
   exception
      when Constraint_Error => Put_Line ("tag-error");
   end;
end Classwide_View_Conversion;
