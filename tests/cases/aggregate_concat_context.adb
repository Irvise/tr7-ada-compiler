with Ada.Text_IO; use Ada.Text_IO;

procedure Aggregate_Concat_Context is
   function Ident (X : Integer) return Integer is (X);

   subtype STE is Integer range 2 .. 10;
   type Color is (Red, Green, Blue);
   type TE is array (STE range <>) of Color;
   type STR is array (STE range <>) of Character;

   function Cat1 return TE is
   begin
      return (Red, Green, Blue) & (7 .. 8 => Red);
   end Cat1;

   function Cat2 return TE is
   begin
      return (Ident (4) .. 3 => Red) & (Green, Blue);
   end Cat2;

   function Cat3 return String is
   begin
      return "TEST" & (7 .. 8 => 'X');
   end Cat3;

   function Cat4 return STR is
   begin
      return "AB" & (5 .. 5 => 'C');
   end Cat4;
begin
   Put_Line (Integer'Image (Cat1'First) & "," &
             Integer'Image (Cat1'Last) & "," &
             Boolean'Image (Cat1 (2) = Red) & "," &
             Boolean'Image (Cat1 (6) = Red));
   Put_Line (Integer'Image (Cat2'First) & "," &
             Integer'Image (Cat2'Last) & "," &
             Boolean'Image (Cat2 (2) = Green) & "," &
             Boolean'Image (Cat2 (3) = Blue));
   Put_Line (Integer'Image (Cat3'First) & "," &
             Integer'Image (Cat3'Last) & "," & Cat3);
   Put_Line (Integer'Image (Cat4'First) & "," &
             Integer'Image (Cat4'Last) & "," &
             Boolean'Image (Cat4 (4) = 'C'));
end Aggregate_Concat_Context;
