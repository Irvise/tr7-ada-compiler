with Ada.Text_IO; use Ada.Text_IO;
with System; use System;
procedure System_Constants is
begin
   Put_Line (Boolean'Image (Min_Int < 0));
   Put_Line (Boolean'Image (Max_Int > 0));
   Put_Line (Integer'Image (Storage_Unit));
   Put_Line (Boolean'Image (System.Max_Digits = 18));
   Put_Line (Boolean'Image (System.Max_Mantissa = 127));
end System_Constants;
