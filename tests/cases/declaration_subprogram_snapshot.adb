with Ada.Text_IO; use Ada.Text_IO;
procedure Declaration_Subprogram_Snapshot is
   function Sub (X, Y : Integer) return Integer is
   begin
      return X - Y;
   end Sub;
begin
   declare
      function F (X : Integer) return Integer is
      begin
         return Sub (X, 1);
      end F;
      function Sub (X, Y : Integer) return Integer is
      begin
         return 100;
      end Sub;
   begin
      Put_Line (Integer'Image (F (5)));
   end;
end Declaration_Subprogram_Snapshot;
