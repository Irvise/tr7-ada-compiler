with Ada.Text_IO; use Ada.Text_IO;
procedure Index_Attribute_Range is
   type J is array (Integer range <>) of Integer;
   subtype A is J (0 .. 50);
   type K is array (1 .. 10) of Integer;
   B : array (A'Range) of Integer;
   C : array (K'Range) of Integer;
   H : J (A'Range);
begin
   Put_Line (Integer'Image (B'First) & "," & Integer'Image (B'Last));
   Put_Line (Integer'Image (C'First) & "," & Integer'Image (C'Last));
   Put_Line (Integer'Image (H'First) & "," & Integer'Image (H'Last));
end Index_Attribute_Range;
