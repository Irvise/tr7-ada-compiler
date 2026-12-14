with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;

procedure Unbounded_Strings is
   use type Unbounded_String;
   U : Unbounded_String := To_Unbounded_String ("Hello");
   V : Unbounded_String := To_Unbounded_String ("world");
begin
   U := Insert (U, Length (U) + 1, " ");
   Put_Line (To_String (U & V));
   U := Overwrite (U, 1, "J");
   Put_Line (To_String (U));
   Put_Line (Integer'Image (Index (U, "world")));
   U := Replace_Slice (U, 1, 5, "Goodbye");
   Put_Line (To_String (U));
end Unbounded_Strings;
