with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Multiway_Trees;

procedure Containers_Indefinite_Multiway_Trees is
   package Trees is new Ada.Containers.Indefinite_Multiway_Trees
     (Element_Type => String);

   use type Trees.Cursor;
   use type Trees.Tree;
   use type Ada.Containers.Count_Type;

   T, U, V : Trees.Tree;
   R : constant Trees.Cursor := T.Root;
   C, D, E : Trees.Cursor;

   procedure Add_One (Item : in out String) is
   begin
      Item (Item'First) := Character'Succ (Item (Item'First));
   end Add_One;

   procedure Show_Subtree (P : in Trees.Cursor) is
   begin
      Put_Line ("S:" & Trees.Element (Position => P));
   end Show_Subtree;

begin
   Put_Line (Boolean'Image (T.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));

   T.Append_Child (Parent => R, New_Item => "a");
   T.Append_Child (Parent => R, New_Item => "bb");
   T.Prepend_Child (Parent => R, New_Item => "ccc");

   Put_Line (Ada.Containers.Count_Type'Image (Trees.Child_Count (Parent => R)));
   C := Trees.First_Child (Parent => R);
   Put_Line ("first:" & Trees.Element (Position => C));
   Put_Line ("last:" & Trees.Last_Child_Element (Parent => R));

   T.Insert_Child (Parent => R,
                   Before => Trees.Last_Child (Parent => R),
                   New_Item => "dddd",
                   Position => E);
   Put_Line ("inserted:" & Trees.Element (Position => E));
   Put_Line (Ada.Containers.Count_Type'Image (Trees.Child_Count (Parent => R)));

   T.Append_Child (Parent => E, New_Item => "child-long");
   D := Trees.Last_Child (Parent => E);
   Put_Line ("depth:" & Ada.Containers.Count_Type'Image
             (Trees.Depth (Position => D)));
   Put_Line ("tree-depth:" & Ada.Containers.Count_Type'Image
             (Trees.Depth (Position => E)));
   Trees.Iterate_Subtree (Position => E, Process => Show_Subtree'Access);

   for P in reverse T.Iterate_Children (Parent => R) loop
      Put_Line ("R:" & Trees.Element (Position => P));
   end loop;

   T.Replace_Element (Position => E, New_Item => "zz");
   Put_Line ("replace:" & Trees.Element (Position => E));
   Put_Line ("old:" & Trees.Element (Position => D));

   C := T.Find (Item => "bb");
   T.Update_Element (Position => C, Process => Add_One'Access);
   Put_Line ("updated:" & Trees.Element (Position => C));
   Put_Line (Boolean'Image (T.Contains (Item => "cb")));
   Put_Line (Boolean'Image (T.Find (Item => "missing") = Trees.No_Element));

   U.Assign (Source => T);
   Put_Line (Boolean'Image (T = U));

   C := T.Find (Item => "child-long");
   T.Copy_Subtree (Parent => Trees.Last_Child (Parent => R),
                   Before => Trees.No_Element,
                   Source => C);
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));
   Put_Line (Boolean'Image (T = U));

   V.Clear;
   V.Append_Child (Parent => V.Root, New_Item => "v1");
   V.Append_Child (Parent => V.Root, New_Item => "v22");
   C := T.Find (Item => "a");
   T.Splice_Children (Target_Parent => R,
                      Before => C,
                      Source => V,
                      Source_Parent => V.Root);
   Put_Line (Boolean'Image (V.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (Trees.Child_Count (Parent => R)));

   C := Trees.First_Child (Parent => R);
   T.Delete_Leaf (Position => C);
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));

   C := T.Find (Item => "zz");
   T.Delete_Subtree (Position => C);
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));

   U.Move (Source => T);
   Put_Line (Boolean'Image (T.Is_Empty));
   Put_Line (Boolean'Image (U.Find (Item => "cb") = Trees.No_Element));

   T.Clear;
   T.Append_Child (Parent => R, New_Item => "alpha");
   T.Append_Child (Parent => R, New_Item => "beta");
   C := Trees.First_Child (Parent => R);

   declare
      CR : Trees.Constant_Reference_Type :=
        T.Constant_Reference (Position => C);
      RF : Trees.Reference_Type := T.Reference (Position => C);
   begin
      Put_Line ("refs:" & CR.Element.all & ":" & RF.Element.all);
      Put_Line ("index:" & T (C));
      RF.Element.all := "ALPHX";
      Put_Line ("changed:" & Trees.Element (Position => C));
   end;

   for P in Trees.Iterate_Subtree (Position => R) loop
      Put_Line ("F:" & Trees.Element (Position => P));
   end loop;
end Containers_Indefinite_Multiway_Trees;
