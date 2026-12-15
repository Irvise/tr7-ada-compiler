with Ada.Text_IO; use Ada.Text_IO;
with System; use System;
procedure System_Constants is
begin
   Put_Line (Boolean'Image (Min_Int < 0));
   Put_Line (Boolean'Image (Max_Int > 0));
   Put_Line (Integer'Image (Storage_Unit));
end System_Constants;
