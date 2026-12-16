with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Sets;
with Ada.Containers.Bounded_Hashed_Sets;

procedure Containers_Hashed_Sets is
   use type Ada.Containers.Hash_Type;
   use type Ada.Containers.Count_Type;

   function Hash (Key : Integer) return Ada.Containers.Hash_Type is
   begin
      return Ada.Containers.Hash_Type (Key / 10);
   end Hash;

   function Equivalent (Left, Right : Integer) return Boolean is
   begin
      return Left / 10 = Right / 10;
   end Equivalent;

   package Sets is new Ada.Containers.Hashed_Sets
     (Element_Type        => Integer,
      Hash                => Hash,
      Equivalent_Elements => Equivalent);

   package Bounded is new Ada.Containers.Bounded_Hashed_Sets
     (Element_Type        => Integer,
      Hash                => Hash,
      Equivalent_Elements => Equivalent);

   S : Sets.Set;
   B : Bounded.Set
     (Capacity => 2,
      Modulus  => Bounded.Default_Modulus (Capacity => 2));
   C : Sets.Cursor;
   BC : Bounded.Cursor;
   Inserted : Boolean := True;
begin
   S.Reserve_Capacity (Capacity => 3);
   Put_Line (Boolean'Image (S.Is_Empty));
   Put_Line (Boolean'Image (S.Capacity >= 3));
   S.Insert (10);
   S.Insert (20);
   Put_Line (Integer'Image (Integer (S.Length)));
   Put_Line (Boolean'Image (S.Contains (14)));
   C := S.Find (Item => 17);
   Put_Line (Integer'Image (Sets.Element (C)));
   S.Exclude (Item => 19);
   Put_Line (Integer'Image (Integer (S.Length)));

   B.Insert (New_Item => 10);
   B.Insert (New_Item => 20);
   Put_Line (Integer'Image (Integer (B.Length)));
   Put_Line (Boolean'Image (B.Contains (14)));
   begin
      B.Insert (New_Item => 30);
      Put_Line ("no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("capacity error");
   end;
   B.Insert (New_Item => 20, Position => BC, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   B.Exclude (Item => 10);
   B.Insert (New_Item => 30);
   Put_Line (Integer'Image (Integer (B.Length)));
   BC := B.Find (Item => 37);
   Put_Line (Integer'Image (Bounded.Element (BC)));
   B.Clear;
   S.Clear;
   Put_Line (Boolean'Image (B.Is_Empty) & ":" &
             Boolean'Image (S.Is_Empty));
end Containers_Hashed_Sets;
