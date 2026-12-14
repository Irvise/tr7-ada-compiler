with Ada.Strings.UTF_Encoding;
with Ada.Strings.UTF_Encoding.Conversions;
with Ada.Strings.UTF_Encoding.Strings;
with Ada.Text_IO; use Ada.Text_IO;

procedure Utf_Encoding is
   use Ada.Strings.UTF_Encoding, Ada.Strings.UTF_Encoding.Conversions,
       Ada.Strings.UTF_Encoding.Strings;
   S : constant String := "A" & Character'Val (16#A1#) & Character'Val (16#FC#);
   E8 : constant UTF_String := Encode (S, UTF_8);
   E16 : constant UTF_String := Encode (S, UTF_16BE);
   C : constant UTF_String := Convert ("Hello", Output_BOM => True);
begin
   Put_Line (Boolean'Image (E8 = (Character'Val (16#41#) &
                                  Character'Val (16#C2#) &
                                  Character'Val (16#A1#) &
                                  Character'Val (16#C3#) &
                                  Character'Val (16#BC#))));
   Put_Line (Boolean'Image (Decode (E8, UTF_8) = S));
   Put_Line (Boolean'Image (Decode (E16, UTF_16BE) = S));
   Put_Line (Boolean'Image (Encoding (BOM_8 & "x") = UTF_8));
   Put_Line (Boolean'Image (Encoding (BOM_16BE & "x") = UTF_16BE));
   Put_Line (Boolean'Image (C (1 .. 3) = BOM_8));
   Put_Line (Boolean'Image (C (4 .. C'Last) = "Hello"));
end Utf_Encoding;
