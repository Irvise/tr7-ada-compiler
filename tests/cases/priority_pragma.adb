with Ada.Text_IO; use Ada.Text_IO;
with System;
with Ada.Dynamic_Priorities;

procedure Priority_Pragma is
   P : constant System.Priority := System.Priority'First + 5;
   pragma Priority (P);
begin
   Put_Line (Boolean'Image (Ada.Dynamic_Priorities.Get_Priority = P));
   declare
      task T;
      task body T is
      begin
         Put_Line (Boolean'Image (Ada.Dynamic_Priorities.Get_Priority = P));
      end T;
   begin
      null;
   end;
end Priority_Pragma;
