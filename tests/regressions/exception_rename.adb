with Ada.Text_IO; use Ada.Text_IO;
procedure Exception_Rename is
   E1 : exception;
   E2 : exception renames E1;
begin
   begin
      raise E1;
   exception
      when E2 => Put_Line ("caught");
   end;
end Exception_Rename;
