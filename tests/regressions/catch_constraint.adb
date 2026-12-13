with Ada.Text_IO; use Ada.Text_IO;
procedure Catchconstraint is
   X : Integer := 1;
   Y : Integer := 0;
begin
   begin
      Put_Line (Integer'Image (X / Y));
   exception
      when Constraint_Error => Put_Line ("caught division");
   end;
end Catchconstraint;
