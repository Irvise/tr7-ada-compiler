with Ada.Text_IO; use Ada.Text_IO;

procedure Array_Index_Enum_Literal_Context is
   type Hue is (Red, Blue, Yellow, 'R', 'B', 'Y');
   type Hue2 is (Red, Blue, Yellow, 'R', 'B', 'Y');
   type Arr1 is array (Hue) of Integer;
   type Arr2 is array (Hue2) of Integer;

   A : Arr1 := (1, 2, 3, 4, 5, 6);
   B : Arr2 := (10, 20, 30, 40, 50, 60);
begin
   A (Red) := 7;
   A ('B') := 8;
   B ('R') := 9;
   Put_Line (Integer'Image (A (Red)) & Integer'Image (A ('R')) &
             Integer'Image (A ('B')) & Integer'Image (B (Red)) &
             Integer'Image (B ('R')));
end Array_Index_Enum_Literal_Context;
