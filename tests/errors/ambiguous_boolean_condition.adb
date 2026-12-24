with Ada.Text_IO; use Ada.Text_IO;
procedure Ambiguous_Boolean_Condition is
   type B1 is new Boolean;
   type B2 is new Boolean;
   function F return B1 is begin return True; end F;
   function F return B2 is begin return False; end F;
begin
   if F then
      Put_Line ("TRUE");
   else
      Put_Line ("FALSE");
   end if;
end Ambiguous_Boolean_Condition;
