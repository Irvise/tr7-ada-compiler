with Ada.Text_IO; use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;

procedure Assertion_Policies is
   pragma Assertion_Policy
     (Static_Predicate => Ignore, Dynamic_Predicate => Check);

   type S is range 0 .. 10 with
     Static_Predicate => S in 0 | 2 | 4 | 6 | 8 | 10;
   type D is range 0 .. 10 with
     Dynamic_Predicate => (D mod 2) = 0;

   X : S := 0;
   Y : D := 0;
begin
   X := 1;
   Put_Line ("static-ignore");

   begin
      Y := 1;
      Put_Line ("dynamic-missed");
   exception
      when Assertion_Error =>
         Put_Line ("dynamic-check");
   end;
end Assertion_Policies;
