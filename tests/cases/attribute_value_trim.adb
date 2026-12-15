with Ada.Text_IO; use Ada.Text_IO;

procedure Attribute_Value_Trim is
   type My_Int is new Integer;
   X : My_Int;
begin
   X := My_Int'Value (My_Int'Image (4));
   Put_Line (Integer'Image (Integer (X)));
   X := My_Int'Value ("   -17  ");
   Put_Line (Integer'Image (Integer (X)));
end Attribute_Value_Trim;
