with Ada.Text_IO; use Ada.Text_IO;
procedure Strmut is
   S : String := "abc";
begin
   S (1) := 'X';
   Put_Line (S);
end Strmut;
