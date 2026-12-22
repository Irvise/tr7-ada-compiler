with Ada.Text_IO; use Ada.Text_IO;
procedure Package_Rename_Expanded is
begin
   DD : declare
      package P is
         X : Integer := 3;
      end P;
   begin
      declare
         package Q renames DD.P;
      begin
         Put_Line (Integer'Image (Q.X));
      end;
   end DD;
end Package_Rename_Expanded;
