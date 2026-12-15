with Ada.Text_IO; use Ada.Text_IO;

procedure Null_String_Slices is
   subtype S is String (5 .. 4);
   X : S;
begin
   X := (1 .. 0 => 'Z');
   X (2 .. 1) := "";
   X (4 .. 2) := (others => 'X');
   X (6 .. 3) := "";
   X (0 .. -1) := (others => 'Y');
   Put_Line (Boolean'Image (X'Length = 0));
   Put_Line (Boolean'Image (X (9 .. 8) = ""));
end Null_String_Slices;
