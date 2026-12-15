with Ada.Text_IO; use Ada.Text_IO;
procedure Extended_Return_Constant is
   function Answer return Integer is
   begin
      return Result : constant Integer := 42;
   end Answer;
begin
   Put_Line (Integer'Image (Answer));
end Extended_Return_Constant;
