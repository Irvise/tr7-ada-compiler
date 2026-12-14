with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Complex_Types;
with Ada.Numerics.Complex_Elementary_Functions;
with Ada.Numerics.Generic_Complex_Types;
with Ada.Numerics.Generic_Complex_Elementary_Functions;

procedure Numerics_Complex is
   package CT renames Ada.Numerics.Complex_Types;
   package CEF renames Ada.Numerics.Complex_Elementary_Functions;

   use type CT.Complex;
   use type CT.Imaginary;

   type My_Real is new Float;
   package GCT is new Ada.Numerics.Generic_Complex_Types (My_Real);
   package GCEF is new Ada.Numerics.Generic_Complex_Elementary_Functions
     (GCT);

   function Near (A, B : Float) return Boolean is
   begin
      return abs (A - B) <= 0.0002 * (1.0 + abs B);
   end Near;

   function Near_C (A, B : CT.Complex) return Boolean is
   begin
      return Near (A.Re, B.Re) and then Near (A.Im, B.Im);
   end Near_C;

   Z : CT.Complex := (3.0, 4.0);
   W : CT.Complex := (1.0, 2.0);
   T : CT.Complex := (0.0, 0.0);
   ZeroC : constant CT.Complex := (0.0, 0.0);
   I : CT.Imaginary := CT.i;
   J : CT.Imaginary;
   Neg_I : CT.Imaginary;
   GZ : GCT.Complex := (1.0, 2.0);
   OK : Boolean := True;
   Raised : Boolean := False;
begin
   CT.Set_Re (X => T, Re => 5.0);
   CT.Set_Im (X => T, Im => 7.0);
   Put_Line ("set-complex=" &
             Boolean'Image (CT.Re (T) = 5.0
                            and then CT.Im (T) = 7.0
                            and then T = (5.0, 7.0)));

   CT.Set_Im (X => J, Im => 3.0);
   Neg_I := -I;
   Put_Line ("set-imaginary=" &
             Boolean'Image (Near (CT.Im (J), 3.0)
                            and then Near (CT.Im (CT.j), 1.0)
                            and then Near (CT.Im (Neg_I), -1.0)));

   Put_Line ("cartesian=" &
             Boolean'Image (
               Near_C (CT.Compose_From_Cartesian (3.0, 8.0), (3.0, 8.0))
               and then Near_C (CT.Compose_From_Cartesian (Re => 6.0),
                                (6.0, 0.0))
               and then Near_C (CT.Compose_From_Cartesian (Im => I),
                                (0.0, 1.0))));

   if not Near_C (CT.Compose_From_Polar (5.0, 90.0, 360.0),
                  (0.0, 5.0)) or else
      not Near_C (CT.Compose_From_Polar (-5.0, 180.0, 360.0),
                  (5.0, 0.0)) or else
      not Near_C (CT.Compose_From_Polar (5.0, 30.0, 360.0),
                  (4.33012702, 2.5)) or else
      not Near_C (CT.Compose_From_Polar (0.0, 30.0, 360.0),
                  (0.0, 0.0)) or else
      not Near (CT.Modulus (Z), 5.0) or else
      not Near (abs Z, 5.0) or else
      not Near (CT.Argument (Z), 0.92729522) or else
      not Near (CT.Argument (Z, 360.0), 53.1301024) or else
      CT.Argument (ZeroC, 360.0) /= 0.0
   then
      OK := False;
   end if;
   Put_Line ("polar-modulus=" & Boolean'Image (OK));

   OK := True;
   if not Near_C (Z + W, (4.0, 6.0)) or else
      not Near_C (Z - W, (2.0, 2.0)) or else
      not Near_C (Z * W, (-5.0, 10.0)) or else
      not Near_C (Z / W, (2.2, -0.4)) or else
      not Near_C (Z + 2.0, (5.0, 4.0)) or else
      not Near_C (2.0 + Z, (5.0, 4.0)) or else
      not Near_C (Z - 2.0, (1.0, 4.0)) or else
      not Near_C (10.0 - W, (9.0, -2.0)) or else
      not Near_C (Z * 3.0, (9.0, 12.0)) or else
      not Near_C (3.0 * Z, (9.0, 12.0)) or else
      not Near_C (Z / 2.0, (1.5, 2.0)) or else
      not Near_C (1.0 / W, (0.2, -0.4)) or else
      not Near_C (W + I, (1.0, 3.0)) or else
      not Near_C (I + W, (1.0, 3.0)) or else
      not Near_C (W - I, (1.0, 1.0)) or else
      not Near_C (I - W, (-1.0, -1.0)) or else
      not Near_C (W * I, (-2.0, 1.0)) or else
      not Near_C (I * W, (-2.0, 1.0)) or else
      not Near_C (W / I, (2.0, -1.0)) or else
      not Near_C (I / W, (0.4, 0.2)) or else
      not Near_C (CT.Conjugate (Z), (3.0, -4.0)) or else
      not Near_C (CT."**" (Z, 2), (-7.0, 24.0)) or else
      not Near_C (CT."**" (I, 2), (-1.0, 0.0)) or else
      not Near_C (CT."**" (I, 3), (0.0, -1.0)) or else
      not Near (CT."*" (I, J), -3.0) or else
      not Near (CT."/" (J, I), 3.0) or else
      not Near (CT.Im (CT."*" (I, 2.0)), 2.0) or else
      not Near (CT.Im (2.0 * I), 2.0) or else
      not Near (CT.Im (CT."/" (1.0, I)), -1.0) or else
      not (I < J and then J >= I and then J > I and then I <= J)
   then
      OK := False;
   end if;
   Put_Line ("operators=" & Boolean'Image (OK));

   if not Near_C (CEF.Sqrt (Z), (2.0, 1.0)) or else
      not Near_C (CEF.Sqrt (CT.Compose_From_Cartesian (-4.0, 0.0)),
                  (0.0, 2.0)) or else
      not Near_C (CEF.Log (Z), (1.60943791, 0.92729522)) or else
      not Near_C (CEF.Exp (W), (-1.13120438, 2.47172667)) or else
      not Near_C (CEF.Exp (I * 1.0), (0.54030231, 0.84147098)) or else
      not Near_C (CEF.Sin (W), (3.16577851, 1.95960104)) or else
      not Near_C (CEF.Cos (W), (2.03272295, -3.05189776)) or else
      not Near_C (CEF.Tan (W), (0.03381283, 1.01479373)) or else
      not Near_C (CEF.Sinh (W), (-0.48905626, 1.40311925)) or else
      not Near_C (CEF.Cosh (W), (-0.64214812, 1.06860742)) or else
      not Near_C (CEF.Tanh (W), (1.16673626, -0.24345820)) or else
      not Near_C (CEF.Cot (W), (0.03279776, -0.98461172))
   then
      OK := False;
   end if;
   Put_Line ("elementary=" & Boolean'Image (OK));

   OK := True;
   if not Near_C (CEF.Arcsin (W / 3.0), (0.27749860, 0.64707531)) or else
      not Near_C (CEF.Arccos (W / 3.0), (1.29329773, -0.64707531)) or else
      not Near_C (CEF.Arctan (W / 3.0), (0.49139679, 0.64123687)) or else
      not Near_C (CEF.Arccot (Z), (0.12248935, -0.15899709)) or else
      not Near_C (CEF.Arcsinh (W), (1.46935174, 1.06344002)) or else
      not Near_C (CEF.Arccosh (Z), (2.30550903, 0.93681246)) or else
      not Near_C (CEF.Arctanh (W / 3.0), (0.22907268, 0.62452321)) or else
      not Near_C (CEF.Arccoth (Z), (0.11750145, 2.98071678)) or else
      not Near_C (CEF."**" (Z, W), (-0.41981254, -0.66045253)) or else
      not Near_C (CEF."**" (Z, 2.0), (-7.0, 24.0)) or else
      not Near_C (CEF."**" (Z, ZeroC), (1.0, 0.0))
   then
      OK := False;
   end if;
   Put_Line ("inverse-elementary=" & Boolean'Image (OK));

   GZ := GCEF.Sin (GZ);
   Put_Line ("generic=" &
             Boolean'Image (Near (Float (GZ.Re), 3.16577851)
                            and then Near (Float (GZ.Im), 1.95960104)));

   Raised := False;
   begin
      T := Z / ZeroC;
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("div-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      T := CEF.Log (ZeroC);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("log-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      T := CEF."**" (ZeroC, ZeroC);
   exception
      when Ada.Numerics.Argument_Error =>
         Raised := True;
   end;
   Put_Line ("pow-zero=" & Boolean'Image (Raised));

   Raised := False;
   begin
      T := CEF.Cot (ZeroC);
   exception
      when Constraint_Error =>
         Raised := True;
   end;
   Put_Line ("cot-zero=" & Boolean'Image (Raised));
end Numerics_Complex;
