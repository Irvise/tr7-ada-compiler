with Ada.Text_IO; use Ada.Text_IO;
procedure Enumsub is
   type Color is (Red, Green, Blue);
   subtype Mid is Color range Green .. Blue;
   type Shade is new Color;
   C : Mid := Blue;
   S : Shade := Green;
begin
   Put_Line (Mid'Image (C));
   Put_Line (Shade'Image (S));
   Put_Line (Color'Image (Color (S)));
end Enumsub;
