with Ada.Strings;
with Ada.Strings.Wide_Fixed;
with Ada.Strings.Wide_Bounded;
with Ada.Text_IO; use Ada.Text_IO;

procedure Wide_Strings_Ops is
   package WF renames Ada.Strings.Wide_Fixed;
   package WB is new Ada.Strings.Wide_Bounded.Generic_Bounded_Length (12);

   Text : constant Wide_String := "  Wide String  ";
   B    : WB.Bounded_Wide_String := WB.To_Bounded_Wide_String ("abc");
begin
   Put_Line (Boolean'Image (WF.Trim (Text, Ada.Strings.Both) = "Wide String"));
   Put_Line (Boolean'Image (WF.Head ("abcdef", 3) = "abc"));
   Put_Line (Boolean'Image (WF.Tail ("abcdef", 3) = "def"));
   Put_Line (Boolean'Image (WF.Index ("abcdef", "cd") = 3));
   Put_Line (Natural'Image (WF.Count ("abababa", "aba")));
   Put_Line (Boolean'Image (WF.Index ("abcabc", "bc", Ada.Strings.Backward) = 5));

   B := WB.Append (B, "def");
   Put_Line (Boolean'Image (WB.To_Wide_String (B) = "abcdef"));
   Put_Line (Natural'Image (WB.Length (B)));
   Put_Line (Boolean'Image (WB.Element (B, 1) = 'a'));
end Wide_Strings_Ops;
