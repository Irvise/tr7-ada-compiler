with Ada.Text_IO; use Ada.Text_IO;
with System;
with Ada.Dynamic_Priorities; use Ada.Dynamic_Priorities;

procedure Dynamic_Priorities_Test is
   Initial : constant System.Priority := Get_Priority;
begin
   Put_Line (Boolean'Image (Initial = System.Default_Priority));
   Put_Line (Boolean'Image (System.Priority'Last - System.Priority'First >= 29));
   Put_Line (Boolean'Image (System.Interrupt_Priority'First =
                            System.Priority'Last + 1));

   Set_Priority (System.Priority'Last);
   Put_Line (Boolean'Image (Get_Priority = System.Priority'Last));
   Set_Priority (Initial);
   Put_Line (Boolean'Image (Get_Priority = Initial));
end Dynamic_Priorities_Test;
