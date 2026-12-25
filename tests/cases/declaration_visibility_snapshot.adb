with Ada.Text_IO; use Ada.Text_IO;
procedure Declaration_Visibility_Snapshot is
begin
   declare
      package Q is
         X : Integer := 7;
      end Q;
      use Q;
      procedure Read is
      begin
         Put_Line (Integer'Image (X));
      end Read;
      X : Boolean := True;
   begin
      Read;
   end;
end Declaration_Visibility_Snapshot;
