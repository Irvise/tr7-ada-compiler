with Ada.Text_IO.Editing; use Ada.Text_IO.Editing;
with Ada.Text_IO; use Ada.Text_IO;

procedure Editing_Decimal is
   type Amount is delta 0.01 digits 8;
   package Output is new Decimal_Output (Amount);
   package Foreign is new Decimal_Output
     (Amount,
      Default_Currency   => "FF",
      Default_Fill       => '*',
      Default_Separator  => '.',
      Default_Radix_Mark => ',');

   P : Picture := To_Picture ("99.99");
   Q : Picture := To_Picture ("$$$$9");
   R : Picture := To_Picture ("-$**_***_**9.99");
begin
   Put_Line (Integer'Image (Output.Length (P)));
   Put_Line (Boolean'Image (Output.Valid (12.34, P)));
   Put_Line (Boolean'Image (Output.Valid (123.45, P)));
   Put_Line (Boolean'Image (Output.Valid (1234.0, Q)));
   Put_Line (Boolean'Image (Output.Valid (51234.0, Q)));
   Put_Line ("[" & Output.Image (12.34, P) & "]");
   Put_Line ("[" & Output.Image (1.0, Q) & "]");
   Put_Line ("[" & Foreign.Image (123456.78, R) & "]");

   declare
      S : String (1 .. 5);
   begin
      Output.Put (S, 1.0, Q);
      Put_Line ("[" & S & "]");
   end;

   begin
      declare
         S : String (1 .. 3);
      begin
         Output.Put (S, 1.0, Q);
         Put_Line ("unexpected");
      end;
   exception
      when Layout_Error =>
         Put_Line ("layout error");
   end;
end Editing_Decimal;
