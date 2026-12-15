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
   Put_Line (Boolean'Image
     (Wide_Character'Image (Wide_Character'Val (256)) =
        "Hex_00000100"));

   begin
      if Character'Value ("Hex_000000FF") = Character'Val (255) then
         Put_Line ("bad-char-hex");
      end if;
   exception
      when Constraint_Error =>
         Put_Line ("char-hex-ce");
   end;

   begin
      if Wide_Character'Wide_Value ("Hex_00010000") =
        Wide_Character'Val (0)
      then
         Put_Line ("bad-wide-range");
      end if;
   exception
      when Constraint_Error =>
         Put_Line ("wide-range-ce");
   end;
end Character_Attributes;
