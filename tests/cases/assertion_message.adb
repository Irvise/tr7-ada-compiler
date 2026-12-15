with Ada.Text_IO; use Ada.Text_IO;
with Ada.Exceptions; use Ada.Exceptions;

procedure Assertion_Message is
   pragma Assertion_Policy (Assert => Check);
begin
   begin
      pragma Assert (False, "custom-assert-message");
      Put_Line ("assert-missed");
   exception
      when E : others =>
         Put_Line (Exception_Message (E));
   end;
end Assertion_Message;
