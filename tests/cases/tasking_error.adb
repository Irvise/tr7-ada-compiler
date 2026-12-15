with Ada.Text_IO; use Ada.Text_IO;
procedure Tasking_Err is
   task T is
      entry E;
   end T;
   task body T is
   begin
      accept E;
   end T;
begin
   T.E;
   delay 0.01;
   begin
      T.E;
      Put_Line ("missing");
   exception
      when Tasking_Error => Put_Line ("tasking-error");
   end;
end Tasking_Err;
