with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Ordered_Maps;

procedure Containers_Indefinite_Ordered_Maps is
   package Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (Key_Type => Integer, Element_Type => String);

   use type Maps.Cursor;
   use type Maps.Map;
   use type Ada.Containers.Count_Type;

   M, N : Maps.Map;
   C, D : Maps.Cursor;
   Inserted : Boolean := False;

   procedure Bump (Key : Integer; Item : in out String) is
   begin
      Item (Item'First) := Character'Succ (Item (Item'First));
   end Bump;

   procedure Show (P : in Maps.Cursor) is
   begin
      Put_Line ("I:" & Integer'Image (Maps.Key (Position => P)) & "=" &
                Maps.Element (Position => P));
   end Show;

begin
   Put_Line (Boolean'Image (M.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));

   M.Insert (Key => 3, New_Item => "three");
   M.Insert (Key => 1, New_Item => "one");
   M.Insert (Key => 2, New_Item => "two");

   Put_Line (Ada.Containers.Count_Type'Image (M.Length));
   Put_Line (Integer'Image (M.First_Key) & ":" & M.First_Element);
   Put_Line (Integer'Image (M.Last_Key) & ":" & M.Last_Element);
   Put_Line ("key2:" & M.Element (Key => 2));

   C := M.Find (Key => 2);
   Put_Line ("cur:" & Maps.Element (Position => C));
   C := M.Floor (Key => 2);
   Put_Line ("floor:" & Integer'Image (Maps.Key (Position => C)));
   C := M.Ceiling (Key => 3);
   Put_Line ("ceil:" & Integer'Image (Maps.Key (Position => C)));
   Put_Line (Boolean'Image (M.Contains (Key => 2)));
   Put_Line (Boolean'Image (M.Contains (Key => 9)));
   Put_Line (Boolean'Image (Maps.Equivalent_Keys (Left => 2, Right => 2)));

   begin
      M.Insert (Key => 2, New_Item => "duplicate");
      Put_Line ("NOERR");
   exception
      when Constraint_Error =>
         Put_Line ("DUPERR");
   end;

   M.Insert (Key => 2, New_Item => "again",
             Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   Put_Line ("still:" & M.Element (Key => 2));
   M.Include (Key => 3, New_Item => "THREE");
   Put_Line ("include:" & M.Element (Key => 3));
   M.Replace (Key => 2, New_Item => "TWO");
   Put_Line ("replace:" & M.Element (Key => 2));

   C := M.Find (Key => 2);
   M.Replace_Element (Position => C, New_Item => "two-long");
   Put_Line ("replace-el:" & Maps.Element (Position => C));

   C := M.Find (Key => 1);
   M.Update_Element (Position => C, Process => Bump'Access);
   Put_Line ("updated:" & Maps.Element (Position => C));

   M.Insert (Key => 4, New_Item => "four");
   M.Insert (Key => 5, New_Item => "five");
   for P in M.Iterate loop
      Put_Line ("F:" & Integer'Image (Maps.Key (Position => P)) & "=" &
                M (P));
   end loop;
   for P in reverse M.Iterate loop
      Put_Line ("R:" & Integer'Image (Maps.Key (Position => P)) & "=" &
                M (P));
   end loop;
   for E of M loop
      Put_Line ("O:" & E);
   end loop;
   Maps.Iterate (Container => M, Process => Show'Access);

   M.Delete (Key => 3);
   M.Exclude (Key => 99);
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));

   N := Maps.Copy (Source => M);
   Put_Line (Boolean'Image (N = M));
   N.Delete_First;
   N.Delete_Last;
   Put_Line (Ada.Containers.Count_Type'Image (N.Length));
   M.Assign (Source => N);
   Put_Line (Boolean'Image (M = N));
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));

   N.Clear;
   N.Move (Source => M);
   Put_Line (Boolean'Image (M.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (N.Length));

   N.Clear;
   N.Insert (Key => 10, New_Item => "aa");
   N.Insert (Key => 20, New_Item => "bb");
   C := N.Find (Key => 10);
   declare
      CR : Maps.Constant_Reference_Type := N.Constant_Reference (Position => C);
      RF : Maps.Reference_Type := N.Reference (Key => 20);
   begin
      Put_Line ("refs:" & CR.Element.all & ":" & RF.Element.all);
      RF.Element.all := "BB";
      Put_Line ("changed:" & N.Element (Key => 20));
   end;
   N (10) := "AA";
   Put_Line ("index:" & N (10));

   M.Clear;
   Put_Line (Boolean'Image (M.Is_Empty));
end Containers_Indefinite_Ordered_Maps;
