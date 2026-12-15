with Ada.Text_IO; use Ada.Text_IO;
procedure Attributes_Width_Length is
   type INT is range -1000 .. 1000;
   type INT2 is new INT range 1E2 .. 1E2;
   subtype NOINT is INT range 1 .. -1;
   subtype S is String (1 .. 4);
   E : String (-1 .. Integer'First);
begin
   Put_Line (Integer'Image (INT2'Width));
   Put_Line (Integer'Image (NOINT'Width));
   Put_Line (Integer'Image (S'Length));
   Put_Line (Integer'Image (E'Length));
end Attributes_Width_Length;
