with Ada.Text_IO; use Ada.Text_IO;

procedure Array_View_Conversion is
   type SubInt is range 0 .. 8;
   type Arr is array (SubInt range <>) of Boolean;
   type ArrI is array (Integer range <>) of Boolean;
   A0 : Arr (0 .. 3) := (others => True);
   A1 : ArrI (-1 .. 7) := (others => True);

   procedure Check (X : IN OUT Arr) is
   begin
      Put_Line ("check-ok");
   end Check;
begin
   Check (Arr (A0));
   begin
      Check (Arr (A1));
      Put_Line ("missing-constraint");
   exception
      when Constraint_Error => Put_Line ("array-conversion-constraint");
   end;
end Array_View_Conversion;
