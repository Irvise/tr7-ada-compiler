with Ada.Text_IO; use Ada.Text_IO;

procedure Numeric is
   subtype Small is Integer range 1 .. 10;
   type Color is (Red, Green, Blue);
   N : Integer := 0;
   X : Float := 1.5;
   Y : Float := 2.0;
   B : Boolean := True;
   C : Character := 'A';
   E : Color := Red;
   function Add (A : Integer; B : Integer := 10) return Integer is
   begin
      return A + B;
   end Add;
begin
   while N < 5 loop
      N := N + 1;
   end loop;
   Put_Line (Integer'Image (N));
   Put_Line (Integer'Image (7 mod 3) & "/" & Integer'Image (7 rem 3));
   Put_Line (Integer'Image (7 / 2));
   Put_Line (Float'Image (X + Y));
   Put_Line (Float'Image (Float (3) / 2.0));
   Put_Line (Boolean'Image (B and then not False));
   Put_Line (Boolean'Image (B or else False));
   Put_Line (Character'Image (C));
   Put_Line (Integer'Image (Character'Pos (C)));
   Put_Line (Character'Image (Character'Val (66)));
   Put_Line (Color'Image (E));
   Put_Line (Color'Image (Color'Succ (E)));
   Put_Line (Color'Image (Color'Pred (Blue)));
   Put_Line (Integer'Image (Add (1)));
   Put_Line (Integer'Image (Add (B => 2, A => 3)));
   case N is
      when 1 .. 3 => Put_Line ("low");
      when 4 | 5 => Put_Line ("high");
      when others => Put_Line ("other");
   end case;
   Put_Line (Integer'Image (Small'First) & ".." & Integer'Image (Small'Last));
end Numeric;
