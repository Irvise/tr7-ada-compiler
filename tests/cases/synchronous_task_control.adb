with Ada.Text_IO; use Ada.Text_IO;
with Ada.Synchronous_Task_Control; use Ada.Synchronous_Task_Control;

procedure Synchronous_Task_Control_Test is
   SO : Suspension_Object;
begin
   Put_Line (Boolean'Image (Current_State (SO)));

   Set_True (SO);
   Put_Line (Boolean'Image (Current_State (SO)));

   Suspend_Until_True (SO);
   Put_Line (Boolean'Image (Current_State (SO)));

   Set_True (SO);
   Set_False (SO);
   Put_Line (Boolean'Image (Current_State (SO)));
end Synchronous_Task_Control_Test;
