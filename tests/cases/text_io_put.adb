with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;
with Ada.Float_Text_IO;
procedure Put is
begin
   Ada.Integer_Text_IO.Put (5); New_Line;
   Ada.Integer_Text_IO.Put (-5); New_Line;
   Ada.Float_Text_IO.Put (1.5); New_Line;
end Put;
