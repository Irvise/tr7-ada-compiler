with Ada.Text_IO; use Ada.Text_IO;
procedure Charsub is
   subtype Lower is Character range 'a' .. 'z';
   C : Lower := 'A';
begin
   Put_Line (Character'Image (C));
end Charsub;
