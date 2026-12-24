with Ada.Text_IO; use Ada.Text_IO;

procedure Qualification_Subtype_Compatible is
   X : Natural := 1;
   Y : Integer := Integer'(X);
   Z : Natural := Natural'(Y);
begin
   Put_Line (Integer'Image (Z));
end Qualification_Subtype_Compatible;
