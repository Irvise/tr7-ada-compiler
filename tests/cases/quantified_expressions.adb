with Ada.Text_IO; use Ada.Text_IO;

procedure Quantified_Expressions is
   type Arr is array (1 .. 6) of Integer;
   A : Arr := (1, 2, 3, 4, 5, 6);
   Empty : array (1 .. 0) of Integer := (others => 0);
   Order : Natural := 0;
   B : Boolean;

   function Check (V : Integer; Expect : Boolean) return Boolean is
   begin
      Order := Order * 10 + V;
      return Expect;
   end Check;

   procedure Modify (X : in out Arr) is
   begin
      for E of X loop
         E := E * 2;
      end loop;
   end Modify;
begin
   B := (for all I in A'Range => A (I) = I);
   Put_Line (Boolean'Image (B));
   B := (for some I in A'Range => A (I) = 4);
   Put_Line (Boolean'Image (B));
   B := (for some I in A'Range => A (I) = 9);
   Put_Line (Boolean'Image (B));
   B := (for all V of A => V > 0);
   Put_Line (Boolean'Image (B));
   B := (for all V of reverse A => V >= 1);
   Put_Line (Boolean'Image (B));
   B := (for all I in Empty'Range => I = 0);
   Put_Line (Boolean'Image (B));
   B := (for some I in Empty'Range => I = 0);
   Put_Line (Boolean'Image (B));
   B := (for all I in 1 .. 4 => Check (I, I < 3));
   Put_Line (Boolean'Image (B));
   Put_Line (Integer'Image (Order));
   B := (for some V of reverse A => Check (V, V = 4));
   Put_Line (Boolean'Image (B));
   Put_Line (Integer'Image (Order));
   Modify (A);
   B := (for all I in A'Range => A (I) = 2 * I);
   Put_Line (Boolean'Image (B));
   Put_Line (A (6)'Image);
end Quantified_Expressions;
