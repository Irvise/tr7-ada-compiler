with Ada.Text_IO; use Ada.Text_IO;
procedure Default_Value_Subtype is
   type SI is range -32768 .. 32767 with Default_Value => -26633;
   subtype SN is SI range 0 .. 32767;
begin
   begin
      declare
         X : SN;
      begin
         Put_Line ("missing");
      end;
   exception
      when Constraint_Error => Put_Line ("constraint-error");
   end;
end Default_Value_Subtype;
