with Ada.Strings; use Ada.Strings;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Ada.Text_IO; use Ada.Text_IO;

procedure Strings_Fixed is
   S : String := "The quick brown fox";
   T : String := "  padded  ";
begin
   Put_Line (Integer'Image (Ada.Strings.Fixed.Index (S, "quick")));
   Put_Line (Integer'Image (Ada.Strings.Fixed.Count (S, "o")));
   Put_Line ("[" & Ada.Strings.Fixed.Trim (T, Both) & "]");
   Ada.Strings.Fixed.Replace_Slice (S, 5, 9, "slow ");
   Put_Line (S);
   Put_Line (Ada.Strings.Fixed."*" (3, 'x'));
end Strings_Fixed;
