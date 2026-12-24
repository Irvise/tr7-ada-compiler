with Ada.Text_IO; use Ada.Text_IO;

procedure Accept_Exception_Propagation is
   My_Error : exception;
   Task_Handled : Boolean := False;
   Caller_Handled : Boolean := False;

   task T is
      entry E;
      entry Done;
   end T;

   task body T is
   begin
      begin
         accept E do
            raise My_Error;
         end E;
      exception
         when My_Error =>
            Task_Handled := True;
      end;
      accept Done;
   end T;
begin
   begin
      T.E;
      Put_Line ("NO CALLER EXCEPTION");
   exception
      when My_Error =>
         Caller_Handled := True;
   end;
   T.Done;
   Put_Line (Boolean'Image (Task_Handled) & Boolean'Image (Caller_Handled));
end Accept_Exception_Propagation;
