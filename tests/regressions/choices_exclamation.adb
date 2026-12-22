with Ada.Text_IO; use Ada.Text_IO;
procedure Choices_Exclamation is
   type Enum is (E1, E2, E3);
   type Rec (A, B : Enum) is record
      C : Integer;
      case A is
         when E1 | E2 => D : Integer;
         when E3 => E : Float;
      end case;
   end record;
   V : Rec := (A | B => E2, C | D => 0);
begin
   Put_Line (Integer'Image (V.D));
end Choices_Exclamation;
