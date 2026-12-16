with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Hashed_Maps;

procedure Containers_Bounded_Hashed is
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

   package Maps is new Ada.Containers.Bounded_Hashed_Maps
     (Key_Type        => Integer,
      Element_Type    => Integer,
      Hash            => Hash,
      Equivalent_Keys => Equivalent);

   M : Maps.Map
     (Capacity => 2,
      Modulus  => Maps.Default_Modulus (Capacity => 2));
   C : Maps.Cursor;
   Inserted : Boolean := False;
begin
   Put_Line (Boolean'Image (M.Is_Empty));
   Put_Line (Integer'Image (Integer (M.Capacity)));
   M.Reserve_Capacity (Capacity => 2);
   M.Insert (Key => 10, New_Item => 1);
   M.Insert (Key => 20, New_Item => 2);
   Put_Line (Integer'Image (Integer (M.Length)));
   Put_Line (Boolean'Image (M.Contains (14)));
   Put_Line (Integer'Image (M.Element (Key => 26)));
   begin
      M.Reserve_Capacity (Capacity => 3);
      Put_Line ("no reserve error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("reserve capacity error");
   end;
   begin
      M.Insert (Key => 30, New_Item => 3);
      Put_Line ("no insert error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("insert capacity error");
   end;
   M.Insert (Key => 21, New_Item => 99, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   M.Include (Key => 10, New_Item => 11);
   Put_Line (Integer'Image (M.Element (Key => 19)));
   M.Delete (Key => 20);
   M.Insert (Key => 30, New_Item => 3);
   Put_Line (Integer'Image (Integer (M.Length)));
   declare
      R : Maps.Reference_Type := M.Reference (Key => 10);
   begin
      R.Element.all := 7;
   end;
   Put_Line (Integer'Image (M.Element (Key => 10)));
   M.Clear;
   Put_Line (Boolean'Image (M.Is_Empty));
end Containers_Bounded_Hashed;
