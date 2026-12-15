with Ada.Text_IO; use Ada.Text_IO;

procedure Modular_Bitwise is
   type U8 is mod 2**8;
   type U7 is mod 127;
   A, B : U8;
   C, D : U7;
   Count : Integer := 0;
begin
   A := 2#10101010#;
   B := 2#11110000#;
   Put_Line (Integer'Image (Integer (A and B)) & "," &
             Integer'Image (Integer (A or B)) & "," &
             Integer'Image (Integer (A xor B)) & "," &
             Integer'Image (Integer (not B)));
   A := 240;
   Put_Line (Integer'Image (Integer (A + 30)) & "," &
             Integer'Image (Integer (-A)) & "," &
             Integer'Image (Integer (A ** 2)));
   C := 100;
   D := 20;
   Put_Line (Integer'Image (Integer (C and D)) & "," &
             Integer'Image (Integer (C or D)) & "," &
             Integer'Image (Integer (C xor D)) & "," &
             Integer'Image (Integer (not C)));
   for X in U7 loop
      Count := Count + 1;
   end loop;
   Put_Line (Integer'Image (Count));
end Modular_Bitwise;
