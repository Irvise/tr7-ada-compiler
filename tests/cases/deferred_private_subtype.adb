with Ada.Text_IO; use Ada.Text_IO;

procedure Deferred_Private_Subtype is
   package P is
      type Priv (D : Integer) is private;
      subtype Priv3 is Priv (3);
   private
      type Priv (D : Integer) is record
         null;
      end record;
   end P;

   use P;

   R : Priv (1);

   type Color is (Red, Green);
   type Color1 is new Color;
   for Color1 use (Red => 2, Green => 7);

   C : Color := Green;
begin
   begin
      if Priv3 (R) = R then
         null;
      end if;
      Put_Line ("priv-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("priv-ce");
   end;

   if Color1 (C) = Green then
      Put_Line ("enum-ok");
   end if;
end Deferred_Private_Subtype;
