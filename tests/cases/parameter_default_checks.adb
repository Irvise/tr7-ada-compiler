with Ada.Text_IO; use Ada.Text_IO;

procedure Parameter_Default_Checks is
   function "&" (X, Y : Integer) return Integer is
   begin
      return 10;
   end "&";

   procedure Show_Default (P : Integer := 6 & 4) is
   begin
      Put_Line (Integer'Image (P));
   end Show_Default;

   procedure Check_Array_Default (Low, High : Integer) is
      type Arr is array (1 .. 2) of Integer range Low .. High;
      procedure Inner (A : Arr := (1, -1)) is
      begin
         Put_Line ("array-body");
      end Inner;
   begin
      Inner;
   exception
      when Constraint_Error => Put_Line ("array-default-constraint");
   end Check_Array_Default;
begin
   Show_Default;
   Put_Line ("A" & "B");
   Check_Array_Default (1, 2);
end Parameter_Default_Checks;
