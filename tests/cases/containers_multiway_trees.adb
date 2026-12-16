with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Multiway_Trees;
with Ada.Containers.Bounded_Multiway_Trees;

procedure Containers_Multiway_Trees is
   package Trees is new Ada.Containers.Multiway_Trees (Integer);
   package BT is new Ada.Containers.Bounded_Multiway_Trees (Integer);

   use type Trees.Cursor;
   use type Trees.Tree;
   use type BT.Cursor;
   use type BT.Tree;
   use type Ada.Containers.Count_Type;

   T, U, V : Trees.Tree;
   R : constant Trees.Cursor := T.Root;
   C, D : Trees.Cursor;

   procedure Add_Five (Item : in out Integer) is
   begin
      Item := Item + 5;
   end Add_Five;

   procedure Show_Subtree (P : in Trees.Cursor) is
   begin
      Put_Line ("S" & Integer'Image (Trees.Element (Position => P)));
   end Show_Subtree;

   procedure Show_Children (P : in Trees.Cursor) is
   begin
      Put_Line ("C" & Integer'Image (Trees.Element (Position => P)));
   end Show_Children;

begin
   Put_Line (Boolean'Image (T.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));

   T.Append_Child (Parent => R, New_Item => 10);
   T.Append_Child (Parent => R, New_Item => 20);
   T.Prepend_Child (Parent => R, New_Item => 5);

   C := Trees.First_Child (Parent => R);
   Put_Line (Integer'Image (Trees.Element (Position => C)));
   Put_Line (Integer'Image (Trees.First_Child_Element (Parent => R)));
   Put_Line (Integer'Image (Trees.Last_Child_Element (Parent => R)));
   C := Trees.Last_Child (Parent => R);
   Put_Line (Boolean'Image (Trees.Is_Leaf (Position => C)));

   T.Insert_Child (Parent => R, Before => C, New_Item => 15, Position => D);
   Put_Line (Integer'Image (Trees.Element (Position => D)));
   Put_Line (Ada.Containers.Count_Type'Image (Trees.Child_Count (Parent => R)));

   T.Append_Child (Parent => D, New_Item => 100);
   T.Append_Child (Parent => D, New_Item => 200);
   C := Trees.First_Child (Parent => D);
   Put_Line (Ada.Containers.Count_Type'Image (Trees.Depth (Position => C)));
   Put_Line (Ada.Containers.Count_Type'Image
             (Trees.Child_Depth (Parent => R, Child => C)));
   Put_Line (Ada.Containers.Count_Type'Image
             (Trees.Subtree_Node_Count (Position => D)));

   T.Update_Element (Position => C, Process => Add_Five'Access);
   Put_Line (Integer'Image (Trees.Element (Position => C)));
   T.Replace_Element (Position => Trees.Last_Child (Parent => D),
                      New_Item => 250);
   T.Swap (I => C, J => Trees.Last_Child (Parent => D));
   Put_Line (Integer'Image
             (Trees.Element (Position => Trees.First_Child (Parent => D))));
   Put_Line (Integer'Image
             (Trees.Element (Position => Trees.Last_Child (Parent => D))));

   Trees.Iterate_Subtree (Position => D, Process => Show_Subtree'Access);
   Trees.Iterate_Children (Parent => R, Process => Show_Children'Access);
   Trees.Reverse_Iterate_Children (Parent => R,
                                   Process => Show_Children'Access);

   for P in Trees.Iterate_Subtree (Position => D) loop
      Put_Line ("F" & Integer'Image (Trees.Element (Position => P)));
   end loop;

   for P in reverse T.Iterate_Children (Parent => R) loop
      Put_Line ("R" & Integer'Image (Trees.Element (Position => P)));
   end loop;

   Put_Line (Boolean'Image (T.Contains (Item => 100)));
   Put_Line (Boolean'Image (Trees.Has_Element (Position => T.Find (Item => 100))));
   Put_Line (Boolean'Image (T.Find (Item => 999) = Trees.No_Element));
   Put_Line (Boolean'Image
             (Trees.Equal_Subtree (Left_Position => D, Right_Position => D)));

   U.Assign (Source => T);
   Put_Line (Boolean'Image (T = U));
   V.Clear;
   V.Append_Child (Parent => V.Root, New_Item => 77);
   V.Append_Child (Parent => V.Root, New_Item => 88);
   C := Trees.Last_Child (Parent => V.Root);
   T.Splice_Subtree (Parent => Trees.Last_Child (Parent => R),
                     Before => Trees.No_Element,
                     Source => V,
                     Position => C);
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));
   Put_Line (Ada.Containers.Count_Type'Image (V.Node_Count));

   C := T.Find (Item => 5);
   T.Splice_Children (Target_Parent => R,
                      Before => C,
                      Source => V,
                      Source_Parent => V.Root);
   Put_Line (Boolean'Image (V.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image
             (Trees.Child_Count (Parent => R)));

   C := Trees.First_Child (Parent => R);
   T.Delete_Leaf (Position => C);
   Put_Line (Ada.Containers.Count_Type'Image
             (Trees.Child_Count (Parent => R)));

   D := T.Find (Item => 15);
   T.Delete_Children (Parent => D);
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));
   T.Delete_Subtree (Position => D);
   Put_Line (Ada.Containers.Count_Type'Image (T.Node_Count));

   U := Trees.Copy (Source => T);
   Put_Line (Boolean'Image (U = T));
   Put_Line (Integer'Image (Trees.Element (Position => U.Find (Item => 20))));

   C := T.Find (Item => 20);
   declare
      CR : Trees.Constant_Reference_Type :=
        T.Constant_Reference (Position => C);
      RF : Trees.Reference_Type :=
        T.Reference (Position => C);
   begin
      Put_Line (Integer'Image (CR.Element.all) & ":" &
                Integer'Image (RF.Element.all));
      Put_Line (Integer'Image (T (C)));
      RF.Element.all := 333;
      Put_Line (Integer'Image (Trees.Element (Position => C)));
   end;

   declare
      BT1 : BT.Tree (Capacity => 4);
      BR : constant BT.Cursor := BT1.Root;
   begin
      BT1.Append_Child (Parent => BR, New_Item => 1);
      BT1.Append_Child (Parent => BR, New_Item => 2);
      BT1.Append_Child (Parent => BR, New_Item => 3);
      Put_Line (Ada.Containers.Count_Type'Image (BT1.Node_Count));
      begin
         BT1.Append_Child (Parent => BR, New_Item => 4);
         Put_Line ("NOERR");
      exception
         when Ada.Containers.Capacity_Error =>
            Put_Line ("CAPERR");
      end;
      for P in BT1.Iterate_Children (Parent => BR) loop
         Put_Line ("B" & Integer'Image (BT.Element (Position => P)));
      end loop;
   end;
end Containers_Multiway_Trees;
