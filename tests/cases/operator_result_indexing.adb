with Ada.Text_IO; use Ada.Text_IO;

procedure Operator_Result_Indexing is
   type Arr is array (1 .. 4) of Integer;
   type Flags is array (1 .. 4) of Boolean;

   M1 : Flags := (True, False, True, False);
   M2 : Flags := (False, False, True, True);

   function Make return Arr is
   begin
      return (5, 6, 7, 8);
   end Make;

   procedure Show (B : Boolean) is
   begin
      if B then
         Put_Line ("true");
      else
         Put_Line ("false");
      end if;
   end Show;
begin
   Put_Line ("" & "&" ("AB", "CD") (3));
   Put_Line ("" & "&" ("AB", "CD") (4));
   Show ("AND" (M1, M2) (3));
   Show ("XOR" (M1, M2) (1));
   Show ("NOT" (M1) (2));
   Put_Line (Integer'Image (Make (2)));
   Put_Line (Integer'Image (Make (4)));
end Operator_Result_Indexing;
