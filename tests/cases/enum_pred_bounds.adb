with Ada.Text_IO; use Ada.Text_IO;
procedure Enum_Pred_Bounds is
   type E is (Zero, One, Two);
   function Id (X : Integer) return Integer is
   begin
      return X;
   end Id;
begin
   begin
      Put_Line (E'Image (E'Pred (E'Val (Id (E'Pos (E'First))))));
   exception
      when Constraint_Error => Put_Line ("pred-error");
   end;
   begin
      Put_Line (E'Image (E'Succ (E'Val (Id (E'Pos (E'Last))))));
   exception
      when Constraint_Error => Put_Line ("succ-error");
   end;
end Enum_Pred_Bounds;
