with Ada.Text_IO; use Ada.Text_IO;
procedure Forward_Completion is
   function F (X : Integer) return Integer;
   function F (X : Integer) return Integer is
   begin
      return X + 1;
   end F;
begin
   Put_Line (Integer'Image (F (4)));
end Forward_Completion;
