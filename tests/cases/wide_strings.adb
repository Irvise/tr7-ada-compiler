with Ada.Strings; use Ada.Strings;
with Ada.Strings.Wide_Fixed;
with Ada.Strings.Wide_Maps; use Ada.Strings.Wide_Maps;
with Ada.Text_IO; use Ada.Text_IO;

procedure Wide_Strings is
   S : Wide_String := "Hello World";
   W : Wide_String := "abcdef";
   V : Wide_Character_Set := To_Set ("aeiou");
begin
   Put_Line (Integer'Image (Ada.Strings.Wide_Fixed.Index (S, "World")));
   Put_Line (Boolean'Image (Is_In ('e', V)));
   Put_Line (Boolean'Image (Is_In ('z', V)));
   Put_Line (Integer'Image (Ada.Strings.Wide_Fixed.Count (S, "l")));
   Put_Line (Boolean'Image
             (Ada.Strings.Wide_Fixed.Trim ("  hi  ", Both) = "hi"));
   Ada.Strings.Wide_Fixed.Replace_Slice (W, 2, 3, "XY");
   Put_Line (Boolean'Image (W = "aXYdef"));
end Wide_Strings;
