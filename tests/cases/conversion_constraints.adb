with Ada.Text_IO; use Ada.Text_IO;

procedure Conversion_Constraints is
   type Week is (Mon, Tue, Wed, Thu, Fri);
   subtype Mid is Week range Tue .. Thu;
   subtype FSmall is Float range -1.0 .. 1.0;

   type Arr is array (Integer range <>) of Integer;
   subtype CArr is Arr (1 .. 3);
   A : Arr (10 .. 12) := (10, 11, 12);
   B : CArr;
   Short : Arr (10 .. 11) := (10, 11);
   W : Week := Fri;
   S : Float := -2.0;
begin
   begin
      if Mid'(W) = Tue then
         null;
      end if;
      Put_Line ("enum-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("enum-ce");
   end;

   begin
      if FSmall'(S) = -1.0 then
         null;
      end if;
      Put_Line ("float-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("float-ce");
   end;

   B := CArr (A);
   Put_Line (Integer'Image (B'First) & "," & Integer'Image (B'Last) &
             "," & Integer'Image (B (1)));

   begin
      B := CArr (Short);
      Put_Line ("len-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("len-ce");
   end;

   declare
      type MyBool is (True, False);
      type NBool is new Boolean;
      V : NBool := NBool'(True);
   begin
      Put_Line (Boolean'Image (V <= False));
      Put_Line (MyBool'Image (MyBool'(True)));
   end;
end Conversion_Constraints;
