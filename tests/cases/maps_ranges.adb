with Ada.Strings.Maps; use Ada.Strings.Maps;
with Ada.Text_IO; use Ada.Text_IO;

procedure Maps_Ranges is
   R : constant Character_Ranges := To_Ranges (To_Set ("ABCXYZ"));
begin
   Put_Line (Character'Image (R (1).Low));
   Put_Line (Character'Image (R (1).High));
   Put_Line (Character'Image (R (2).Low));
   Put_Line (Character'Image (R (2).High));
   Put_Line (Natural'Image (R'Length));
   Put_Line ("[" & To_Domain (To_Mapping ("abc", "xyz")) & "]");
   Put_Line ("[" & To_Range (To_Mapping ("abc", "xyz")) & "]");
end Maps_Ranges;
