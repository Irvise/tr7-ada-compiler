with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Hashed_Sets;

procedure Containers_Indefinite_Hashed_Sets is
   use type Ada.Containers.Hash_Type;
   use type Ada.Containers.Count_Type;

   function Hash (Item : String) return Ada.Containers.Hash_Type is
   begin
      return Ada.Containers.Hash_Type (Character'Pos (Item (Item'First))) * 17;
   end Hash;

   function Equivalent (Left, Right : String) return Boolean is
   begin
      return Left = Right;
   end Equivalent;

   package Sets is new Ada.Containers.Indefinite_Hashed_Sets
     (Element_Type        => String,
      Hash                => Hash,
      Equivalent_Elements => Equivalent);

   function Key_Of (Item : String) return Integer is
   begin
      return Character'Pos (Item (Item'First));
   end Key_Of;

   function Key_Hash (Key : Integer) return Ada.Containers.Hash_Type is
   begin
      return Ada.Containers.Hash_Type (Key) * 17;
   end Key_Hash;

   function Key_Equivalent (Left, Right : Integer) return Boolean is
   begin
      return Left = Right;
   end Key_Equivalent;

   package Keys is new Sets.Generic_Keys
     (Key_Type        => Integer,
      Key             => Key_Of,
      Hash            => Key_Hash,
      Equivalent_Keys => Key_Equivalent);

   use type Sets.Cursor;
   use type Sets.Set;

   S, T, U : Sets.Set;
   C : Sets.Cursor;
   Inserted : Boolean := False;
   Count : Natural := 0;
   Chars : Natural := 0;

begin
   S.Reserve_Capacity (Capacity => 8);
   Put_Line (Boolean'Image (S.Capacity >= 8));
   Put_Line (Boolean'Image (S.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));

   S.Insert (New_Item => "alpha");
   S.Insert (New_Item => "axe");
   S.Insert (New_Item => "bb");
   S.Insert (New_Item => "ccc");
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));
   Put_Line (Boolean'Image (S.Contains (Item => "alpha")));
   Put_Line (Boolean'Image (S.Contains (Item => "axe")));
   Put_Line (Boolean'Image (S.Contains (Item => "zz")));

   C := S.Find (Item => "bb");
   Put_Line ("find:" & Sets.Element (Position => C));
   Put_Line (Boolean'Image (Sets.Equivalent_Elements (Left => C, Right => "bb")));
   Put_Line (Boolean'Image (Sets.Equivalent_Elements (Left => C, Right => "cc")));

   S.Insert (New_Item => "bb", Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   S.Include (New_Item => "new-one");
   Put_Line (Boolean'Image (S.Contains (Item => "new-one")));
   S.Insert (New_Item => "delta", Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));

   C := S.Find (Item => "alpha");
   S.Replace_Element (Position => C, New_Item => "alphi");
   Put_Line (Boolean'Image (S.Contains (Item => "alphi")));
   Put_Line (Boolean'Image (S.Contains (Item => "alpha")));

   S.Delete (Item => "axe");
   S.Exclude (Item => "missing");
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));

   for P in S.Iterate loop
      Count := Count + 1;
      Chars := Chars + Sets.Element (Position => P)'Length;
   end loop;
   Put_Line (Integer'Image (Count) & ":" & Integer'Image (Chars));

   Count := 0;
   Chars := 0;
   for E of S loop
      Count := Count + 1;
      Chars := Chars + E'Length;
   end loop;
   Put_Line (Integer'Image (Count) & ":" & Integer'Image (Chars));

   T.Insert (New_Item => "bb");
   T.Insert (New_Item => "ccc");
   T.Insert (New_Item => "gamma");
   U := S or T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   Put_Line (Boolean'Image (U.Contains (Item => "alpha")));
   Put_Line (Boolean'Image (U.Contains (Item => "gamma")));
   U := S and T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U := S - T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U := S xor T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   Put_Line (Boolean'Image (Sets.Equivalent_Sets (Left => S, Right => S)));
   Put_Line (Boolean'Image (Sets.Overlap (Left => S, Right => T)));
   Put_Line (Boolean'Image (Sets.Is_Subset (Subset => T, Of_Set => U)));

   U.Clear;
   U.Insert (New_Item => "aaa");
   U.Union (Source => T);
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U.Difference (Source => S);
   Put_Line (Boolean'Image (U.Contains (Item => "aaa")));

   C := S.Find (Item => "bb");
   Put_Line (Integer'Image (Keys.Key (Position => C)));
   Put_Line ("key-element:" & Keys.Element (S, Key => Character'Pos ('b')));
   C := Keys.Find (S, Key => Character'Pos ('b'));
   Put_Line ("key-find:" & Sets.Element (Position => C));
   Keys.Replace (S, Key => Character'Pos ('b'), New_Item => "beta");
   Put_Line ("key-replace:" & Sets.Element (Position => Keys.Find (S, Key => Character'Pos ('b'))));
   Put_Line ("key-contains:" & Boolean'Image (Keys.Contains (S, Key => Character'Pos ('c'))));
   Keys.Exclude (S, Key => Character'Pos ('d'));
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));

   U := Sets.Copy (Source => S);
   Put_Line (Boolean'Image (Sets.Equivalent_Sets (Left => U, Right => S)));
   T.Clear;
   T.Assign (Source => S);
   Put_Line (Boolean'Image (Sets.Equivalent_Sets (Left => T, Right => S)));
   U.Clear;
   U.Move (Source => T);
   Put_Line (Boolean'Image (T.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));

   C := S.Find (Item => "alphi");
   declare
      CR : Sets.Constant_Reference_Type :=
        Sets.Constant_Reference (S, Position => C);
      R : Keys.Reference_Type :=
        Keys.Reference_Preserving_Key (S, Key => Character'Pos ('b'));
   begin
      Put_Line ("refs:" & CR.Element.all & ":" & R.Element.all);
      R.Element.all := "best";
      Put_Line ("changed:" & Sets.Element (Position => Keys.Find (S, Key => Character'Pos ('b'))));
   end;

   S.Clear;
   Put_Line (Boolean'Image (S.Is_Empty));
end Containers_Indefinite_Hashed_Sets;
