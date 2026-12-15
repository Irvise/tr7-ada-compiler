with Ada.Text_IO; use Ada.Text_IO;

procedure Character_Attributes is
begin
   Put_Line (Character'Image (Character'Val (0)));
   Put_Line (Character'Image (Character'Val (153)));
   Put_Line (Boolean'Image
     (Character'Value ("RESERVED_153") = Character'Val (153)));
   Put_Line (Boolean'Image
     (Wide_Character'Image (Wide_Character'Val (65534)) =
        "Hex_0000FFFE"));
   Put_Line (Boolean'Image
     (Wide_Character'Wide_Value
       (Wide_Character'Wide_Image (Wide_Character'Val (161))) =
        Wide_Character'Val (161)));
end Character_Attributes;
