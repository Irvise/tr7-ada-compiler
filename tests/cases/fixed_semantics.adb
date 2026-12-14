with Ada.Text_IO; use Ada.Text_IO;
procedure Fixed_Semantics is
   type F1 is delta 0.01 range -10.0 .. 10.0;
   type D1 is delta 0.1 digits 4;
   type D2 is delta 0.01 digits 5;

   X : F1 := 0.0;
   Y : D1 := 0.0;
   Z : D2 := 0.0;
   V : Float := 1.236;
begin
   Put_Line ("delta-small=" &
             Boolean'Image (Float'Image (Float (F1'Delta)) =
                            " 1.00000E-02" and then
                            Float'Image (Float (F1'Small)) =
                            " 7.81250E-03" and then
                            Float'Image (Float (D1'Small)) =
                            " 1.00000E-01"));

   Put_Line ("bounds=" &
             Boolean'Image (Float'Image (Float (D1'First)) =
                            "-9.99900E+02" and then
                            Float'Image (Float (D1'Last)) =
                            " 9.99900E+02" and then
                            Float'Image (Float (D2'First)) =
                            "-9.99990E+02" and then
                            Float'Image (Float (D2'Last)) =
                            " 9.99990E+02"));

   X := F1 (V);
   Put_Line ("ord-pos=" & Float'Image (Float (X)));
   V := -1.236;
   X := F1 (V);
   Put_Line ("ord-neg=" & Float'Image (Float (X)));
   V := 1.234;
   X := F1 (V);
   Put_Line ("ord-trunc=" & Float'Image (Float (X)));

   V := 123.46;
   Y := D1 (V);
   Put_Line ("dec1=" & Float'Image (Float (Y)));
   V := 123.456;
   Z := D2 (V);
   Put_Line ("dec2=" & Float'Image (Float (Z)));

   V := 10.006;
   X := F1 (V);
   Put_Line ("edge=" & Float'Image (Float (X)));
   V := 999.96;
   Y := D1 (V);
   Put_Line ("dec-edge=" & Float'Image (Float (Y)));

   V := 10.1;
   begin
      X := F1 (V);
      Put_Line ("range-pos=missing");
   exception
      when Constraint_Error =>
         Put_Line ("range-pos=ok");
   end;

   V := -10.1;
   begin
      X := F1 (V);
      Put_Line ("range-neg=missing");
   exception
      when Constraint_Error =>
         Put_Line ("range-neg=ok");
   end;

   V := 1000.0;
   begin
      Y := D1 (V);
      Put_Line ("range-dec=missing");
   exception
      when Constraint_Error =>
         Put_Line ("range-dec=ok");
   end;
end Fixed_Semantics;
