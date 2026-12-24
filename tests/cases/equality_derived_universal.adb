with Ada.Text_IO; use Ada.Text_IO;

procedure Equality_Derived_Universal is
   type My is new Integer;
   function "=" (L, R : Integer) return Boolean is
   begin
      return False;
   end "=";
   X : My := 0;
begin
   Put_Line ("X=0:" & Boolean'Image (X = 0));
   Put_Line ("X=0+0:" & Boolean'Image (X = 0 + 0));
   Put_Line ("X/=0+0:" & Boolean'Image (X /= 0 + 0));
   Put_Line ("0=0+0:" & Boolean'Image (0 = 0 + 0));
   Put_Line ("Int0=0+0:" & Boolean'Image (Integer'(0) = 0 + 0));
end Equality_Derived_Universal;
