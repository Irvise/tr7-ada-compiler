with Ada.Numerics;
with Ada.Numerics.Elementary_Functions;
with Ada.Numerics.Generic_Elementary_Functions;
with Ada.Text_IO; use Ada.Text_IO;

procedure Numerics_Elementary is
   use Ada.Numerics;

   package EF renames Ada.Numerics.Elementary_Functions;

   type My_Float is new Float;
   package GEF is new Ada.Numerics.Generic_Elementary_Functions (My_Float);

   function Near (A, B : Float) return Boolean is
   begin
      return abs (A - B) <= 0.0001 * (1.0 + abs B);
   end Near;

   function Near_M (A, B : My_Float) return Boolean is
   begin
      return abs (A - B) <= 0.0001 * (1.0 + abs B);
   end Near_M;

   X : Float := 0.0;
   Y : My_Float := 0.0;
   OK : Boolean := True;
   Raised : Boolean := False;
begin
   Put_Line ("constants=" &
             Boolean'Image (Near (Pi, 3.14159265)
                             and Near (e, 2.71828183)));

   if not Near (EF.Sqrt (2.0), 1.41421356) or else
      EF.Sqrt (0.0) /= 0.0 or else
      not Near (EF.Exp (1.0), 2.71828183) or else
      EF.Exp (0.0) /= 1.0 or else
      not Near (EF.Log (e), 1.0) or else
      not Near (EF.Log (8.0, 2.0), 3.0) or else
      EF.Log (1.0) /= 0.0 or else
      not Near (EF."**" (2.0, 3.0), 8.0)
   then
      OK := False;
   end if;

   Put_Line ("log-exp-pow=" & Boolean'Image (OK));
   OK := True;

   if not Near (EF.Sin (0.5), 0.47942554) or else
      not Near (EF.Cos (0.5), 0.87758256) or else
      not Near (EF.Tan (0.5), 0.54630249) or else
      not Near (EF.Cot (0.5), 1.83048772) or else
      EF.Sin (0.0) /= 0.0 or else
      EF.Cos (0.0) /= 1.0 or else
      EF.Tan (0.0) /= 0.0
   then
      OK := False;
   end if;

   Put_Line ("trig=" & Boolean'Image (OK));
   OK := True;

   if EF.Sin (X => 90.0, Cycle => 360.0) /= 1.0 or else
      EF.Sin (270.0, 360.0) /= -1.0 or else
      EF.Cos (X => 90.0, Cycle => 360.0) /= 0.0 or else
      EF.Cos (180.0, 360.0) /= -1.0 or else
      not Near (EF.Sin (30.0, 360.0), 0.5) or else
      not Near (EF.Tan (45.0, Cycle => 360.0), 1.0) or else
      not Near (EF.Cot (45.0, 360.0), 1.0)
   then
      OK := False;
   end if;

   Put_Line ("cycle-trig=" & Boolean'Image (OK));
   OK := True;

   if not Near (EF.Arcsin (0.5), 0.52359878) or else
      not Near (EF.Arccos (0.5), 1.04719755) or else
      not Near (EF.Arctan (1.0), 0.78539816) or else
      not Near (EF.Arctan (1.0, 1.0), 0.78539816) or else
      not Near (EF.Arccot (1.0), 0.78539816) or else
      not Near (EF.Arccot (-1.0), 2.35619449) or else
      EF.Arcsin (0.0) /= 0.0 or else
      EF.Arccos (1.0) /= 0.0 or else
      EF.Arctan (Y => 0.0) /= 0.0 or else
      EF.Arccot (1.0, 0.0) /= 0.0 or else
      not Near (EF.Arcsin (1.0, 360.0), 90.0) or else
      not Near (EF.Arccos (0.0, Cycle => 360.0), 90.0) or else
      not Near (EF.Arctan (1.0, 1.0, Cycle => 360.0), 45.0) or else
      not Near (EF.Arccot (1.0, 1.0, 360.0), 45.0)
   then
      OK := False;
   end if;

   Put_Line ("inverse-trig=" & Boolean'Image (OK));
   OK := True;

   if not Near (EF.Sinh (1.0), 1.17520119) or else
      not Near (EF.Cosh (1.0), 1.54308063) or else
      not Near (EF.Tanh (1.0), 0.76159416) or else
      not Near (EF.Coth (1.0), 1.31303529) or else
      not Near (EF.Arcsinh (1.0), 0.88137359) or else
      not Near (EF.Arccosh (2.0), 1.31695790) or else
      not Near (EF.Arctanh (0.5), 0.54930614) or else
      not Near (EF.Arccoth (2.0), 0.54930614) or else
      EF.Sinh (0.0) /= 0.0 or else
      EF.Cosh (0.0) /= 1.0 or else
      EF.Tanh (0.0) /= 0.0 or else
      EF.Arcsinh (0.0) /= 0.0 or else
      EF.Arccosh (1.0) /= 0.0 or else
      EF.Arctanh (0.0) /= 0.0
   then
      OK := False;
   end if;

   Put_Line ("hyperbolic=" & Boolean'Image (OK));
   OK := True;

   Y := GEF.Sin (My_Float (0.5));
   if not Near_M (Y, My_Float (0.47942554)) or else
      not Near_M (GEF."**" (My_Float (2.0), My_Float (3.0)),
                  My_Float (8.0)) or else
      not Near_M (GEF.Log (My_Float (8.0), My_Float (2.0)),
                  My_Float (3.0))
   then
      OK := False;
   end if;

   Put_Line ("generic=" & Boolean'Image (OK));

   Raised := False;
   begin
      X := EF.Sqrt (-1.0);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("sqrt-error=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Log (X => -1.0);
   exception
      when Ada.Numerics.Argument_Error =>
         Raised := True;
   end;
   Put_Line ("log-error=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Log (0.0);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("log-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Tan (270.0, 360.0);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("tan-quarter=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Cot (0.0);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("cot-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Coth (0.0);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("coth-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Arctan (Y => 0.0, X => 0.0);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("atan-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Arctan (Y => Pi, Cycle => 0.0);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("atan-cycle=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Arcsin (1.1);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("asin-error=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Arccosh (0.5);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("acosh-error=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Arctanh (1.0);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("atanh-edge=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF.Arctanh (2.0);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("atanh-error=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF."**" (-1.0, 2.0);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("pow-error=" & Boolean'Image (Raised));

   Raised := False;
   begin
      X := EF."**" (0.0, 0.0);
   exception
      when Argument_Error =>
         Raised := True;
   end;
   Put_Line ("pow-zero=" & Boolean'Image (Raised));
end Numerics_Elementary;
