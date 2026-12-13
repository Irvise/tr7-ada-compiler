with Ada.Text_IO; use Ada.Text_IO;
procedure Bare is
   procedure Maybe (B : Boolean) is
   begin
      if B then Put_Line ("yes"); return; end if;
      Put_Line ("no");
   end Maybe;
begin
   Maybe (True);
   Maybe (False);
end Bare;
