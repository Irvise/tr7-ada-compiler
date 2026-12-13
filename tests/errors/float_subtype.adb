with Ada.Text_IO; use Ada.Text_IO;
procedure Floatsub is
   subtype Unit is Float range 0.0 .. 1.0;
   X : Unit := 2.5;
begin
   Put_Line (Float'Image (X));
end Floatsub;
