with Ada.Text_IO; use Ada.Text_IO;
procedure Standard_ASCII is
   use Standard.ASCII;
begin
   Put_Line (Integer'Image (Character'Pos (HT)));
end Standard_ASCII;
