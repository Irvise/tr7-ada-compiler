with Ada.Text_IO.Editing; use Ada.Text_IO.Editing;
with Ada.Text_IO; use Ada.Text_IO;

procedure Editing_Decimal is
   type Amount is delta 0.01 digits 8;
   package Output is new Decimal_Output (Amount);

   P : Picture := To_Picture ("99.99");
   Q : Picture := To_Picture ("$$$$9");
begin
   Put_Line (Integer'Image (Output.Length (P)));
   Put_Line (Boolean'Image (Output.Valid (12.34, P)));
   Put_Line (Boolean'Image (Output.Valid (123.45, P)));
   Put_Line (Boolean'Image (Output.Valid (1234.0, Q)));
   Put_Line (Boolean'Image (Output.Valid (51234.0, Q)));
end Editing_Decimal;
