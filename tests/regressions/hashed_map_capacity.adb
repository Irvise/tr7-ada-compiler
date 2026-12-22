with Ada.Containers.Hashed_Maps;
with Ada.Text_IO; use Ada.Text_IO;
procedure Hashed_Map_Capacity is
   use type Ada.Containers.Count_Type;
   function Hash (K : Integer) return Ada.Containers.Hash_Type is
   begin
      return Ada.Containers.Hash_Type (K);
   end Hash;
   function Eq (L, R : Integer) return Boolean is
   begin
      return L = R;
   end Eq;
   package Maps is new Ada.Containers.Hashed_Maps (Integer, Integer, Hash, Eq);
   A : Maps.Map;
   B : Maps.Map;
begin
   for I in 1 .. 10 loop
      A.Include (I, I);
   end loop;
   B := A;
   Put_Line (Boolean'Image (Maps.Capacity (B) >= Maps.Length (B)));
end Hashed_Map_Capacity;
