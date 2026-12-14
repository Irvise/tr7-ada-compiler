with Ada.Strings; use Ada.Strings;
with Ada.Strings.Wide_Wide_Fixed;
with Ada.Strings.Wide_Wide_Maps; use Ada.Strings.Wide_Wide_Maps;
with Ada.Wide_Wide_Characters.Handling;
with Ada.Text_IO; use Ada.Text_IO;

procedure Wide_Wide_Strings is
   S : Wide_Wide_String := "Hello";
   V : Wide_Wide_Character_Set := To_Set ("aei");
begin
   Put_Line (Integer'Image
             (Ada.Strings.Wide_Wide_Fixed.Index (S, "llo")));
   Put_Line (Boolean'Image (Is_In ('e', V)));
   Put_Line (Boolean'Image (Is_In ('o', V)));
   Put_Line (Boolean'Image
             (Ada.Wide_Wide_Characters.Handling.To_Lower ('A') = 'a'));
   Put_Line (Boolean'Image
             (Ada.Wide_Wide_Characters.Handling.To_Upper ("abc") = "ABC"));
   Put_Line (Boolean'Image
             (Ada.Strings.Wide_Wide_Fixed.Trim ("  hi  ", Both) = "hi"));
end Wide_Wide_Strings;
