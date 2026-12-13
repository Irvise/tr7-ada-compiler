with Ada.Text_IO; use Ada.Text_IO;

procedure Features is
   type Color is (Red, Green, Blue);
   type Vec is array (1 .. 5) of Integer;
   type Point is record
      X, Y : Integer;
   end record;

   V : Vec := (10, 20, 30, 40, 50);
   P : Point := (X => 1, Y => 2);
   S : String := "hello";
   C : Color := Green;
   Sum : Integer := 0;
   X : Integer := 3;
   Y : Integer := 7;

   procedure Swap (A, B : in out Integer) is
      T : Integer := A;
   begin
      A := B;
      B := T;
   end Swap;

   function Fib (N : Integer) return Integer is
   begin
      if N < 2 then
         return N;
      else
         return Fib (N - 1) + Fib (N - 2);
      end if;
   end Fib;
begin
   for I in V'Range loop
      Sum := Sum + V (I);
   end loop;
   Put_Line (Integer'Image (Sum));
   Swap (X, Y);
   Put_Line (Integer'Image (X) & "," & Integer'Image (Y));
   P.X := P.X + 10;
   Put_Line (Integer'Image (P.X) & "," & Integer'Image (P.Y));
   Put_Line (Integer'Image (S'Length));
   Put_Line (S (1 .. 3));
   for I in reverse 1 .. 3 loop
      Put_Line (Integer'Image (I));
   end loop;
   case C is
      when Red => Put_Line ("red");
      when Green => Put_Line ("green");
      when others => Put_Line ("other");
   end case;
   Put_Line (Color'Image (C));
   Put_Line (Integer'Image (Fib (10)));
end Features;
