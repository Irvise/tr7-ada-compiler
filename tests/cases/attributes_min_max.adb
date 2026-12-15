with Ada.Text_IO; use Ada.Text_IO;

procedure Attributes_Min_Max is
   type Byte is mod 256;
   N : Natural := Natural'Min (2 ** 32, Natural'Max (7, 9));
   B : Byte := Byte'Max (3, 250);
   C : Character := Character'Min ('Z', 'A');
begin
   Put_Line (Natural'Image (N));
   Put_Line (Byte'Image (B));
   Put_Line (Character'Image (C));
   Put_Line (Integer'Image (Integer'Min (-5, 2)));
   Put_Line (Integer'Image (Integer'Max (-5, 2)));
end Attributes_Min_Max;
