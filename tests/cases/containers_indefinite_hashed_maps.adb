with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Hashed_Maps;

procedure Containers_Indefinite_Hashed_Maps is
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

   package Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (Key_Type        => Integer,
      Element_Type    => String,
      Hash            => Hash,
      Equivalent_Keys => Equivalent);

   use type Maps.Cursor;
   use type Maps.Map;

   M, N : Maps.Map;
   C, D : Maps.Cursor;
   Inserted : Boolean := False;
   Count : Natural := 0;
   Chars : Natural := 0;

   procedure Bump (Key : Integer; Item : in out String) is
   begin
      Item (Item'First) := Character'Succ (Item (Item'First));
   end Bump;

begin
   M.Reserve_Capacity (Capacity => 8);
   Put_Line (Boolean'Image (M.Capacity >= 8));
   Put_Line (Boolean'Image (M.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));

   M.Insert (Key => 11, New_Item => "aa");
   M.Insert (Key => 21, New_Item => "bbb");
   M.Insert (Key => 30, New_Item => "cccc");
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));
   Put_Line (Boolean'Image (M.Contains (Key => 11)));
   Put_Line (Boolean'Image (M.Contains (Key => 12)));
   Put_Line (Boolean'Image (M.Contains (Key => 99)));
   Put_Line ("equiv:" & M.Element (Key => 12));

   C := M.Find (Key => 12);
   Put_Line (Integer'Image (Maps.Key (Position => C)));
   Put_Line (Boolean'Image (Maps.Equivalent_Keys (Left => C, Right => 11)));

   M.Insert (Key => 12, New_Item => "duplicate",
             Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   M.Include (Key => 12, New_Item => "included");
   Put_Line ("include:" & M.Element (Key => 11));
   M.Replace (Key => 12, New_Item => "replaced");
   Put_Line ("replace:" & M.Element (Key => 11));

   C := M.Find (Key => 11);
   M.Replace_Element (Position => C, New_Item => "lengthy");
   Put_Line ("replace-el:" & M.Element (Key => 11));
   C := M.Find (Key => 21);
   M.Update_Element (Position => C, Process => Bump'Access);
   Put_Line ("updated:" & M.Element (Key => 21));

   for P in M.Iterate loop
      Count := Count + 1;
      Chars := Chars + Maps.Element (Position => P)'Length;
   end loop;
   Put_Line (Integer'Image (Count) & ":" & Integer'Image (Chars));

   Chars := 0;
   for E of M loop
      Chars := Chars + E'Length;
   end loop;
   Put_Line (Integer'Image (Chars));

   N := Maps.Copy (Source => M);
   Put_Line (Boolean'Image (N = M));
   Put_Line (Ada.Containers.Count_Type'Image (N.Length));
   N.Delete (Key => 11);
   N.Delete (Key => 21);
   Put_Line (Ada.Containers.Count_Type'Image (N.Length));

   N := Maps.Copy (Source => M);
   C := N.First;
   N.Delete (Position => C);
   Put_Line (Ada.Containers.Count_Type'Image (N.Length));

   N.Clear;
   N.Move (Source => M);
   Put_Line (Boolean'Image (M.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (N.Length));

   N.Clear;
   N.Insert (Key => 10, New_Item => "alpha");
   N.Insert (Key => 20, New_Item => "beta");
   C := N.Find (Key => 10);
   D := N.Find (Key => 20);
   declare
      CR : Maps.Constant_Reference_Type := N.Constant_Reference (Position => C);
      RF : Maps.Reference_Type := N.Reference (Key => 20);
   begin
      Put_Line ("refs:" & CR.Element.all & ":" & RF.Element.all);
      RF.Element.all := "BETA";
      Put_Line ("changed:" & N.Element (Key => 20));
   end;
   N (10) := "ALPHA";
   Put_Line ("index:" & N (10));

   M.Clear;
   Put_Line (Boolean'Image (M.Is_Empty));
end Containers_Indefinite_Hashed_Maps;
