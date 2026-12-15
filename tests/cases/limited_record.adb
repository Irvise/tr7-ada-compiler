with Ada.Text_IO; use Ada.Text_IO;
procedure Limited_Record is
   type R is limited record
      X : Integer := 1;
   end record;
   type N is limited null record;
   V : R;
begin
   Put_Line (Integer'Image (V.X) & " limited");
end Limited_Record;
