with Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Package_Names is
   package P1 is
      package Child is
         X : constant Integer := 1;
      end Child;
   end P1;
   package P2 is
      package Child is
         X : constant Integer := 2;
      end Child;
   end P2;
   package R1 renames P1.Child;
   package R2 renames P2.Child;
begin
   Put_Line (Integer'Image (R1.X));
   Put_Line (Integer'Image (R2.X));
   DD : declare
      package Q1 is
         package Child is
            X : constant Integer := 3;
         end Child;
      end Q1;
      package Q2 is
         package Child is
            X : constant Integer := 4;
         end Child;
      end Q2;
      package S1 renames Q1.Child;
      package S2 renames Q2.Child;
   begin
      Put_Line (Integer'Image (S1.X));
      Put_Line (Integer'Image (S2.X));
   end DD;
end Nested_Package_Names;
