with Ada.Text_IO; use Ada.Text_IO;

procedure Composite_Equality is
   package Enum_Pkg is
      type Mode is (Off, On, Auto);
   end Enum_Pkg;
   use all type Enum_Pkg.Mode;

   type Point is record
      X : Integer := 0;
      Y : Integer := 0;
   end record;

   function "=" (L, R : Point) return Boolean is
   begin
      return L.X = R.X;
   end "=";

   type Wrapper is record
      P : Point;
      Tag : Integer := 0;
   end record;

   type Point_Array is array (1 .. 3) of Point;

   P1 : Point := (X => 1, Y => 10);
   P2 : Point := (X => 1, Y => 20);
   P3 : Point := (X => 2, Y => 10);

   W1 : Wrapper := (P => P1, Tag => 5);
   W2 : Wrapper := (P => P2, Tag => 5);
   W3 : Wrapper := (P => P1, Tag => 6);

   A1 : Point_Array := (others => P1);
   A2 : Point_Array := (others => P2);
   A3 : Point_Array := (others => P3);

   function "<" (L, R : Integer) return Boolean is
   begin
      return Standard.">=" (L, R);
   end "<";

   M : Enum_Pkg.Mode := On;
   One : Integer := 1;
   Two : Integer := 2;
begin
   Put_Line (Boolean'Image (P1 = P2));
   Put_Line (Boolean'Image (P1 = P3));
   Put_Line (Boolean'Image (W1 = W2));
   Put_Line (Boolean'Image (W1 = W3));
   Put_Line (Boolean'Image (A1 = A2));
   Put_Line (Boolean'Image (A1 = A3));
   Put_Line (Boolean'Image (P1 in P1 | P3));
   Put_Line (Boolean'Image (P1 not in P2 | P3));
   Put_Line (Boolean'Image (One < Two));
   Put_Line (Boolean'Image (M = On));
   Put_Line (Enum_Pkg.Mode'Image (M));
end Composite_Equality;
