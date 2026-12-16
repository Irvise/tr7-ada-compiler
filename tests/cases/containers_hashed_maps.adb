with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Maps;


procedure Containers_Hashed_Maps is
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

   package Maps is new Ada.Containers.Hashed_Maps
     (Key_Type        => Integer,
      Element_Type    => Integer,
      Hash            => Hash,
      Equivalent_Keys => Equivalent);

   M : Maps.Map;
   C, D : Maps.Cursor;
   Inserted : Boolean := False;
   Total : Integer := 0;
begin
   M.Reserve_Capacity (Capacity => 4);
   Put_Line (Boolean'Image (M.Is_Empty));
   Put_Line (Boolean'Image (M.Capacity >= 4));
   for I in 1 .. 6 loop
      M.Insert (Key => I * 10, New_Item => I);
   end loop;
   Put_Line (Integer'Image (Integer (M.Length)));
   Put_Line (Boolean'Image (M.Capacity >= 6));
   Put_Line (Boolean'Image (M.Contains (30)));

   Put_Line (Boolean'Image (M.Contains (24)));
   Put_Line (Integer'Image (M.Element (Key => 26)));
   C := M.Find (Key => 30);
   D := M.Find (Key => 20);
   Put_Line (Integer'Image (M.Element (Key => 30)));
   Put_Line (Integer'Image (Maps.Key (C)));
   Put_Line (Boolean'Image (Maps.Equivalent_Keys (Left => C, Right => 30)));
   Put_Line (Boolean'Image (Maps.Equivalent_Keys (Left => C, Right => D)));
   C := M.Find (Key => 23);
   Put_Line (Integer'Image (Maps.Key (C)));

   M.Insert (Key => 20, New_Item => 99, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   M.Include (70, 7);
   M.Replace (10, 11);
   M.Delete (Key => 40);
   M.Exclude (99);
   Put_Line (Integer'Image (Integer (M.Length)));

   for Cur in M.Iterate loop
      Total := Total + M (Cur);
   end loop;
   Put_Line (Integer'Image (Total));

   declare
      R : Maps.Reference_Type := M.Reference (Key => 20);
   begin
      R.Element.all := 22;
   end;
   M (30) := 33;
   Put_Line (Integer'Image (M.Element (Key => 20)) & ":" &
             Integer'Image (M.Element (Key => 30)));

   declare
      N : Maps.Map := Maps.Copy (Source => M);
   begin
      N.Delete (Key => 10);
      Put_Line (Integer'Image (Integer (N.Length)) & ":" &
                Integer'Image (Integer (M.Length)));
   end;

   M.Clear;
   Put_Line (Boolean'Image (M.Is_Empty));
end Containers_Hashed_Maps;
