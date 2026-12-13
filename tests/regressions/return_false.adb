with Ada.Text_IO; use Ada.Text_IO;
procedure Returnfalse is
   function F (X : Boolean) return Boolean is
   begin
      return X;
   end F;
begin
   Put_Line (Boolean'Image (F (False)));
end Returnfalse;
