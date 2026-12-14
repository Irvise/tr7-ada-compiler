with Ada.Strings.Maps; use Ada.Strings.Maps;
with Ada.Text_IO; use Ada.Text_IO;

procedure Strings_Maps is
   use type Character_Set;
   Vowels : Character_Set := To_Set ("aeiou");
   A      : Character_Set := To_Set ("abcde");
   B      : Character_Set := To_Set ("fghij");
begin
   Put_Line (Boolean'Image (Is_In ('a', Vowels)));
   Put_Line (Boolean'Image (Is_In ('z', Vowels)));
   Put_Line (Boolean'Image (Is_Subset (Vowels, A)));
   Put_Line (To_Sequence (A or Vowels));
   Put_Line (To_Sequence (A and Vowels));
   Put_Line (To_Sequence (A xor B));

   declare
      M : Character_Mapping := To_Mapping ("abc", "xyz");
   begin
      Put_Line (Character'Image (Value (M, 'b')));
   end;
end Strings_Maps;
