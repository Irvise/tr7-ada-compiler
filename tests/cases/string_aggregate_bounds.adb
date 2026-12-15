with Ada.Text_IO; use Ada.Text_IO;
procedure String_Aggregate_Bounds is
   S0 : constant String := "";
   S1 : constant String := S0;
   S2 : constant String := (1 .. 0 => 'Z');
   S3 : constant String := ('A', 'B', 'C');
   S6 : constant String := (6 .. 12 => 'Q');
   S7 : constant String := S3 (3 .. 1);
   S9 : constant String := S0 & S1 & S2 & S7;
begin
   Put_Line (Integer'Image (S2'First) & "," & Integer'Image (S2'Last));
   Put_Line (Integer'Image (S3'First) & "," & Integer'Image (S3'Last));
   Put_Line (Integer'Image (S6'First) & "," & Integer'Image (S6'Last) & "," & Integer'Image (S6'Length));
   Put_Line (Integer'Image (S9'First) & "," & Integer'Image (S9'Last) & "," & Integer'Image (S9'Length));
end String_Aggregate_Bounds;
