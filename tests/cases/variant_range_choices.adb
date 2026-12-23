with Ada.Text_IO; use Ada.Text_IO;
procedure Variant_Range_Choices is
   type Kind is (A, B, C);
   type Rec (K : Kind) is record
      case K is
         when A .. B => X : Integer;
         when C => Y : Integer;
      end case;
   end record;
   R : Rec := (K => B, X => 5);
begin
   Put_Line (Integer'Image (R.X));
end Variant_Range_Choices;
