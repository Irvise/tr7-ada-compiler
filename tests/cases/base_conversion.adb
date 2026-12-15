with Ada.Text_IO; use Ada.Text_IO;

procedure Base_Conversion is
   pragma Assertion_Policy (Ignore);

   type Prime is range 2 .. 20 with
     Static_Predicate => Prime in 2 | 3 | 5 | 7 | 11 | 13 | 17 | 19;

   X : Prime := Prime'Base (11);
begin
   Put_Line (Boolean'Image (Prime'Base (11) = 11));
   Put_Line (Integer'Image (Integer (Prime'Base (11))));
   Put_Line (Boolean'Image (X in Prime));
   Put_Line (Boolean'Image (Prime'Base (11) in Prime));
end Base_Conversion;
