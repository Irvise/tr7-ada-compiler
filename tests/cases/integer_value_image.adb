with Ada.Text_IO; use Ada.Text_IO;

procedure Integer_Value_Image is
begin
   Put_Line (Natural'Image (-1E2));
   Put_Line (Integer'Image (Integer'Value (" -001E2")));
   Put_Line (Integer'Image (Integer'Value ("03_45")));
   Put_Line (Integer'Image (Integer'Value ("-2#1111_1111#")));
   Put_Line (Integer'Image (Integer'Value ("  -16#E#E1")));

   begin
      Put_Line (Integer'Image (Integer'Value ("5/0")));
   exception
      when Constraint_Error =>
         Put_Line ("bad-1");
   end;

   begin
      Put_Line (Integer'Image (Integer'Value ("244_E1")));
   exception
      when Constraint_Error =>
         Put_Line ("bad-2");
   end;

   begin
      Put_Line (Integer'Image (Integer'Value ("16#FF")));
   exception
      when Constraint_Error =>
         Put_Line ("bad-3");
   end;
end Integer_Value_Image;
