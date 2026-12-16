with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Ordered_Sets;

procedure Containers_Indefinite_Ordered_Sets is
   package Sets is new Ada.Containers.Indefinite_Ordered_Sets
     (Element_Type => String);

   function Key_Of (Item : String) return Integer is
   begin
      return Character'Pos (Item (Item'First));
   end Key_Of;

   package Keys is new Sets.Generic_Keys
     (Key_Type => Integer, Key => Key_Of);

   use type Sets.Cursor;
   use type Sets.Set;
   use type Ada.Containers.Count_Type;

   S, T, U : Sets.Set;
   C : Sets.Cursor;
   Inserted : Boolean := False;

   procedure Show (P : in Sets.Cursor) is
   begin
      Put_Line ("I:" & Sets.Element (Position => P));
   end Show;

begin
   Put_Line (Boolean'Image (S.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));

   S.Insert (New_Item => "ccc");
   S.Insert (New_Item => "alpha");
   S.Insert (New_Item => "bb");
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));
   Put_Line ("first:" & S.First_Element);
   Put_Line ("last:" & S.Last_Element);
   Put_Line (Boolean'Image (S.Contains (Item => "bb")));
   Put_Line (Boolean'Image (S.Contains (Item => "zz")));

   C := S.Find (Item => "bb");
   Put_Line ("find:" & Sets.Element (Position => C));
   C := S.Floor (Item => "cc");
   Put_Line ("floor:" & Sets.Element (Position => C));
   C := S.Ceiling (Item => "cc");
   Put_Line ("ceil:" & Sets.Element (Position => C));

   S.Insert (New_Item => "bb", Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   S.Include (New_Item => "bb");
   C := S.Find (Item => "bb");
   S.Replace_Element (Position => C, New_Item => "bbb");
   Put_Line (Boolean'Image (S.Contains (Item => "bbb")));
   S.Insert (New_Item => "delta", Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   S.Delete (Item => "alpha");
   S.Exclude (Item => "missing");
   Put_Line (Ada.Containers.Count_Type'Image (S.Length));

   for P in S.Iterate loop
      Put_Line ("F:" & Sets.Element (Position => P));
   end loop;
   for P in reverse S.Iterate loop
      Put_Line ("R:" & Sets.Element (Position => P));
   end loop;
   for E of S loop
      Put_Line ("O:" & E);
   end loop;
   Sets.Iterate (Container => S, Process => Show'Access);

   T.Insert (New_Item => "bb");
   T.Insert (New_Item => "bbb");
   T.Insert (New_Item => "ccc");
   T.Insert (New_Item => "gamma");
   U := S or T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U := S and T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U := S - T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U := S xor T;
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   Put_Line (Boolean'Image (Sets.Equivalent_Sets (Left => S, Right => T)));
   Put_Line (Boolean'Image (Sets.Overlap (Left => S, Right => T)));
   Put_Line (Boolean'Image (Sets.Is_Subset (Subset => T, Of_Set => S)));

   U.Clear;
   U.Insert (New_Item => "aaa");
   U.Union (Source => T);
   Put_Line (Ada.Containers.Count_Type'Image (U.Length));
   U.Difference (Source => S);
   Put_Line ("diff-first:" & U.First_Element);

   C := S.First;
   Put_Line (Integer'Image (Keys.Key (Position => C)));
   Put_Line ("key-element:" & Keys.Element (S, Key => Character'Pos ('c')));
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

   C := S.First;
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
end Containers_Indefinite_Ordered_Sets;
