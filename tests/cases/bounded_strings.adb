with Ada.Strings; use Ada.Strings;
with Ada.Strings.Bounded;
with Ada.Strings.Maps;
with Ada.Text_IO; use Ada.Text_IO;
procedure Bounded_Strings is
   package B10 is new Ada.Strings.Bounded.Generic_Bounded_Length (10);
   use type B10.Bounded_String;
   T : B10.Bounded_String := B10.To_Bounded_String ("abcdefghij");
   Start : Positive := 1;
   Stop  : Natural := 0;
begin
   Put_Line (B10.To_String (B10.Append (T, "xyz", Left)));
   Put_Line (B10.To_String (B10.Head (T, 4)));
   Put_Line (B10.To_String (B10.Tail (T, 3)));
   Put_Line (Integer'Image (B10.Length (B10.Replicate (3, "ab", Right))));
   Put_Line (Integer'Image (B10.Count (T, "b")));
   B10.Find_Token (T, Ada.Strings.Maps.To_Set ("cd"), Inside, Start, Stop);
   Put_Line (Integer'Image (Start) & ":" & Integer'Image (Stop));
end Bounded_Strings;
