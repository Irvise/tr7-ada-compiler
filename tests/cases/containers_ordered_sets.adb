with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Sets;

procedure Containers_Ordered_Sets is
   use type Ada.Containers.Count_Type;
   package Sets is new Ada.Containers.Ordered_Sets (Integer);

   function Key_Of (Element : Integer) return Integer is
   begin
      return Element / 10;
   end Key_Of;

   package Keys is new Sets.Generic_Keys
     (Key_Type => Integer,
      Key      => Key_Of);

   S, T, U : Sets.Set;
   C : Sets.Cursor;
   Inserted : Boolean := False;
   Total : Integer := 0;
   Sum : Integer := 0;
   use type Sets.Set;
   use type Sets.Cursor;
begin
   Put_Line (Boolean'Image (S.Is_Empty));
   S.Insert (New_Item => 10);
   S.Insert (New_Item => 20);
   S.Insert (New_Item => 30);
   S.Insert (New_Item => 40);
   Put_Line (Integer'Image (Integer (S.Length)));
   Put_Line (Integer'Image (S.First_Element) & ":" &
             Integer'Image (S.Last_Element));
   Put_Line (Boolean'Image (S.Contains (Item => 20)));

   C := S.Find (Item => 30);
   Put_Line (Integer'Image (Sets.Element (C)));
   C := S.Floor (Item => 25);
   Put_Line (Integer'Image (Sets.Element (C)));
   C := S.Ceiling (Item => 25);
   Put_Line (Integer'Image (Sets.Element (C)));

   Put_Line (Integer'Image (Keys.Key (C)));
   Put_Line (Integer'Image (Keys.Element (S, Key => 3)));
   C := Keys.Find (S, Key => 2);
   Put_Line (Integer'Image (Sets.Element (C)));
   Keys.Replace (S, Key => 2, New_Item => 21);
   Put_Line (Integer'Image (Sets.Element (Keys.Find (S, Key => 2))));
   Keys.Exclude (S, Key => 4);
   Put_Line (Integer'Image (Integer (S.Length)));

   S.Insert (New_Item => 5, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   S.Insert (New_Item => 5, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   S.Include (New_Item => 15);
   S.Delete (Item => 5);
   S.Exclude (Item => 999);
   Put_Line (Integer'Image (Integer (S.Length)));

   for E of S loop
      Total := Total * 10 + E;
   end loop;
   Put_Line (Integer'Image (Total));

   Sum := 0;
   for Cur in S.Iterate loop
      Sum := Sum + S (Cur);
   end loop;
   Put_Line (Integer'Image (Sum));

   T.Insert (15);
   T.Insert (30);
   T.Insert (40);
   U := S or T;
   Put_Line (Integer'Image (Integer (U.Length)));
   U := S and T;
   Put_Line (Integer'Image (Integer (U.Length)));
   U := S - T;
   Put_Line (Integer'Image (Integer (U.Length)));
   U := S xor T;
   Put_Line (Integer'Image (Integer (U.Length)));

   U.Clear;
   U.Insert (New_Item => 10);
   U.Union (Source => T);
   Put_Line (Integer'Image (Integer (U.Length)));
   U.Difference (Source => S);
   Put_Line (Integer'Image (Integer (U.Length)));

   declare
      CR : Sets.Constant_Reference_Type :=
        Sets.Constant_Reference (S, Position => S.First);
      R : Keys.Reference_Type :=
        Keys.Reference_Preserving_Key (S, Key => 1);
   begin
      Put_Line (Integer'Image (CR.Element.all));
      R.Element.all := 10;
      Put_Line (Integer'Image (Keys.Key (Keys.Find (S, Key => 1))));
   end;

   S.Clear;
   Put_Line (Boolean'Image (S.Is_Empty));
end Containers_Ordered_Sets;
