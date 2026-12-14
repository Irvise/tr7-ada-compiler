with Ada.Characters.Handling; use Ada.Characters.Handling;
with Ada.Characters.Latin_1;
with Ada.Text_IO; use Ada.Text_IO;

procedure Characters_Handling is
begin
   Put_Line (Boolean'Image (Is_Lower ('a')));
   Put_Line (Boolean'Image (Is_Digit ('7')));
   Put_Line (Boolean'Image (To_Upper ('q') = 'Q'));
   Put_Line (Boolean'Image (To_Lower ("ABC") = "abc"));
   Put_Line (Boolean'Image
             (To_Basic (Ada.Characters.Latin_1.LC_E_Acute) = 'e'));
   Put_Line (Boolean'Image
             (Is_ISO_646 (Ada.Characters.Latin_1.Cent_Sign)));
   Put_Line (Boolean'Image
             (To_ISO_646 (Ada.Characters.Latin_1.Cent_Sign, '*') = '*'));
end Characters_Handling;
