with Ada.Calendar; use Ada.Calendar;
with Ada.Text_IO; use Ada.Text_IO;

procedure Calendar_Ops is
   T : constant Time := Time_Of (2024, 2, 29);
begin
   Put_Line (Integer'Image (Year (T)));
   Put_Line (Integer'Image (Month (T)));
   Put_Line (Integer'Image (Day (T)));
   Put_Line (Boolean'Image (T = Time_Of (2024, 2, 29)));
end Calendar_Ops;
