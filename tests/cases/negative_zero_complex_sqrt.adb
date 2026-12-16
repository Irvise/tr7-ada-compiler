with Ada.Text_IO; use Ada.Text_IO;
with Ada.Numerics.Complex_Types;
with Ada.Numerics.Complex_Elementary_Functions;

procedure Negative_Zero_Complex_Sqrt is
   package CT renames Ada.Numerics.Complex_Types;
   package CEF renames Ada.Numerics.Complex_Elementary_Functions;
   Positive : constant CT.Complex :=
     CT.Compose_From_Cartesian (-1.0, 0.0);
   Negative : constant CT.Complex :=
     CT.Compose_From_Cartesian (-1.0, -0.0);
   R1 : constant CT.Complex := CEF.Sqrt (Positive);
   R2 : constant CT.Complex := CEF.Sqrt (Negative);
begin
   Put_Line (Boolean'Image (CT.Re (R1) = 0.0 and CT.Im (R1) = 1.0));
   Put_Line (Boolean'Image (CT.Re (R2) = 0.0 and CT.Im (R2) = -1.0));
end Negative_Zero_Complex_Sqrt;
