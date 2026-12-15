with Ada.Text_IO; use Ada.Text_IO;

procedure Variant_Absent_Component is
   type V (D : Integer := 0) is record
      case D is
         when 1 =>
            X : Integer;
         when others =>
            Y : Integer;
      end case;
   end record;

   R : V := (D => 1, X => 3);
begin
   begin
      Put_Line (Integer'Image (R.Y));
   exception
      when Constraint_Error =>
         Put_Line ("constraint");
   end;
end Variant_Absent_Component;
