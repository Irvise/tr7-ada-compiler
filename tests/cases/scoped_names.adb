with Ada.Text_IO; use Ada.Text_IO;
procedure Scoped_Names is
   X : Integer := 1;
   procedure Show (Y : Integer) is
      Z : Integer := Y + 1;
   begin
      Put_Line (Integer'Image (Z));
   end Show;
begin
   Show (1);
   declare
      X : Integer := 3;
   begin
      Put_Line (Integer'Image (X));
   end;
   Put_Line (Integer'Image (X));
end Scoped_Names;
