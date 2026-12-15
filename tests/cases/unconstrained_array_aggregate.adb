with Ada.Text_IO; use Ada.Text_IO;
procedure Unconstrained_Array_Aggregate is
   type Vec is array (Integer range <>) of Integer;
   type Mat is array (Integer range <>, Integer range <>) of Integer;
   V : constant Vec := (10 .. 11 => 5);
   M : constant Mat := (1 .. 2 => (3 .. 4 => 7));
   M2 : constant Mat := (1 | 2 | 3 => (2 | 3 | 4 => 9));
begin
   Put_Line (Integer'Image (V'First) & "," & Integer'Image (V'Last) & "," & Integer'Image (V (10)));
   Put_Line (Integer'Image (M'First (1)) & "," & Integer'Image (M'Last (1)) & "," &
             Integer'Image (M'First (2)) & "," & Integer'Image (M'Last (2)) & "," &
             Integer'Image (M (2, 4)));
   Put_Line (Integer'Image (M2'First (1)) & "," & Integer'Image (M2'Last (1)) & "," &
             Integer'Image (M2'First (2)) & "," & Integer'Image (M2'Last (2)) & "," &
             Integer'Image (M2 (3, 4)));
end Unconstrained_Array_Aggregate;
