with Ada.Text_IO.Editing; use Ada.Text_IO.Editing;
with Ada.Text_IO; use Ada.Text_IO;

procedure Editing_Valid is
   P : Picture;
begin
   Put_Line (Boolean'Image (Valid ("999.99")));
   Put_Line (Boolean'Image (Valid ("**Z")));
   P := To_Picture ("$zz9.99");
   Put_Line (Pic_String (P));
   Put_Line (Boolean'Image (Blank_When_Zero (P)));

   P := To_Picture ("999", Blank_When_Zero => True);
   Put_Line (Boolean'Image (Blank_When_Zero (P)));

   begin
      P := To_Picture ("<<<");
      Put_Line ("unexpected");
   exception
      when Picture_Error =>
         Put_Line ("picture error");
   end;
end Editing_Valid;
