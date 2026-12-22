with Ada.Containers.Hashed_Sets;
with Ada.Text_IO; use Ada.Text_IO;
procedure Hashed_Set_Replace is
   function Hash (K : Integer) return Ada.Containers.Hash_Type is
   begin
      return Ada.Containers.Hash_Type (K mod 7);
   end Hash;
   function Eq (L, R : Integer) return Boolean is
   begin
      return L = R;
   end Eq;
   package Sets is new Ada.Containers.Hashed_Sets (Integer, Hash, Eq);
   use Sets;
   S : Set;
   C : Cursor;
begin
   Insert (S, 1);
   Insert (S, 2);
   C := Find (S, 1);
   Replace_Element (S, C, 100);
   Put_Line ("contains100" & Boolean'Image (Contains (S, 100)));
   C := Find (S, 100);
   Put_Line ("find100" & Boolean'Image (Has_Element (C)));
end Hashed_Set_Replace;
