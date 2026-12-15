with Ada.Text_IO; use Ada.Text_IO;
procedure Variant_Others_Null is
   type R (D : Integer := 0) is record
      case D is
         when 1 =>
            X : Integer;
         when others =>
            null;
      end case;
   end record;
   V : R (2);
begin
   Put_Line ("variant-null");
end Variant_Others_Null;
