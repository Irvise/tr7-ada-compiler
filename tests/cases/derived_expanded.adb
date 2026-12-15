with Ada.Text_IO; use Ada.Text_IO;

procedure Derived_Expanded is
   package P is
      type DB is new Boolean range False .. True;
      F : DB := False;
      T : DB := True;
   end P;

   package Outer is
      package Q is
         type Pair is array (1 .. 2) of Integer;
         function Init (I : Integer) return Pair;
         procedure Swap (V : in out Pair);
      end Q;
      type Couple is new Q.Pair;
   end Outer;

   package body Outer is
      package body Q is
         function Init (I : Integer) return Pair is
            A : Pair;
         begin
            A (1) := I;
            A (2) := I + 1;
            return A;
         end Init;

         procedure Swap (V : in out Pair) is
            Tmp : Integer := V (1);
         begin
            V (1) := V (2);
            V (2) := Tmp;
         end Swap;
      begin
         null;
      end Q;
   begin
      null;
   end Outer;

   V : Outer.Couple := Outer.Init (1);
   X : P.DB := P.FALSE;
begin
   if P."AND" (P.T, P."NOT" (P.F)) then
      Put_Line ("and-not");
   end if;
   if P."=" (X, P.F) then
      Put_Line ("equal-false");
   end if;
   Put_Line (Integer'Image (Integer (V (1))) & "," &
             Integer'Image (Integer (V (2))));
   Outer.Swap (V);
   Put_Line (Integer'Image (Integer (V (1))) & "," &
             Integer'Image (Integer (V (2))));
end Derived_Expanded;
