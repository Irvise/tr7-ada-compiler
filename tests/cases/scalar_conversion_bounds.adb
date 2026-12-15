with Ada.Text_IO; use Ada.Text_IO;

procedure Scalar_Conversion_Bounds is
   type M is mod 256;
   X : M;
   Z : Integer;

   function To_M_Float (V : Float) return M is
   begin
      return M (V);
   end To_M_Float;

   function To_M_Duration (V : Duration) return M is
   begin
      return M (V);
   end To_M_Duration;

   function To_Int (V : Float) return Integer is
   begin
      return Integer (V);
   end To_Int;

   F : Float := Float'Last;
   D1 : Duration := Duration'First;
   D2 : Duration := Duration'Last;
begin
   begin
      X := To_M_Float (F);
      Put_Line ("float-last-bad");
   exception
      when Constraint_Error => Put_Line ("float-last-constraint");
   end;

   begin
      X := To_M_Duration (D1);
      Put_Line ("duration-first-bad");
   exception
      when Constraint_Error => Put_Line ("duration-first-constraint");
   end;

   begin
      X := To_M_Duration (D2);
      Put_Line ("duration-last-bad");
   exception
      when Constraint_Error => Put_Line ("duration-last-constraint");
   end;

   Z := To_Int (2.5);
   Put_Line (Integer'Image (Z));
   Z := To_Int (-2.5);
   Put_Line (Integer'Image (Z));
   Z := To_Int (2.4);
   Put_Line (Integer'Image (Z));
   X := To_M_Float (2.5);
   Put_Line (M'Image (X));
end Scalar_Conversion_Bounds;
