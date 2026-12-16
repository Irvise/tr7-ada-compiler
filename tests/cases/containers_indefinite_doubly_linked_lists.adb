with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;

procedure Containers_Indefinite_Doubly_Linked_Lists is
   package Lists is new Ada.Containers.Indefinite_Doubly_Linked_Lists
     (Element_Type => String);
   package Sorting is new Lists.Generic_Sorting ("<" => ">");

   use type Lists.Cursor;
   use type Lists.List;
   use type Ada.Containers.Count_Type;

   L, M, N : Lists.List;
   C, D : Lists.Cursor;

   procedure Bump (Item : in out String) is
   begin
      Item (Item'First) := Character'Succ (Item (Item'First));
   end Bump;

   procedure Show (P : in Lists.Cursor) is
   begin
      Put_Line ("I:" & Lists.Element (Position => P));
   end Show;

begin
   Put_Line (Boolean'Image (L.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (L.Length));

   L.Append (New_Item => "alpha");
   L.Append (New_Item => "bb");
   L.Prepend (New_Item => "c");
   L.Append (New_Item => "dddd");

   Put_Line (Ada.Containers.Count_Type'Image (L.Length));
   C := L.First;
   D := L.Last;
   Put_Line ("first:" & Lists.Element (Position => C));
   Put_Line ("last:" & Lists.Element (Position => D));
   Put_Line ("first-elem:" & L.First_Element);
   Put_Line ("last-elem:" & L.Last_Element);

   D := Lists.Next (Position => C);
   Put_Line ("next:" & Lists.Element (Position => D));
   D := Lists.Previous (Position => D);
   Put_Line ("prev:" & Lists.Element (Position => D));
   Put_Line (Boolean'Image (Lists.Has_Element (D)));

   L.Insert (Before => D, New_Item => "inserted");
   Put_Line (Ada.Containers.Count_Type'Image (L.Length));
   Lists.Iterate (Container => L, Process => Show'Access);

   C := L.Find (Item => "bb");
   L.Replace_Element (Position => C, New_Item => "very-long-b");
   Put_Line ("replaced:" & Lists.Element (Position => C));

   C := L.Find (Item => "alpha");
   L.Update_Element (Position => C, Process => Bump'Access);
   Put_Line ("updated:" & Lists.Element (Position => C));
   Put_Line (Boolean'Image (L.Contains (Item => "blpha")));
   Put_Line (Boolean'Image (L.Contains (Item => "missing")));

   C := L.Reverse_Find (Item => "c");
   Put_Line ("rfind:" & Lists.Element (Position => C));
   Put_Line (Boolean'Image (L.Find (Item => "none") = Lists.No_Element));

   L.Reverse_Elements;
   Lists.Iterate (Container => L, Process => Show'Access);

   M.Clear;
   M.Insert (Before => Lists.No_Element, New_Item => "a");
   C := M.Last;
   M.Insert (Before => Lists.No_Element,
             New_Item => "bb",
             Position => D,
             Count => 2);
   M.Insert (Before => D,
             New_Item => "ccc",
             Position => D,
             Count => 3);
   Put_Line ("cursor-value:" & Lists.Element (Position => C));
   Lists.Iterate (Container => M, Process => Show'Access);

   M.Swap_Links (I => M.First, J => D);
   Lists.Iterate (Container => M, Process => Show'Access);
   M.Swap (I => M.Last, J => Lists.Previous (Lists.Previous (M.Last)));
   Lists.Iterate (Container => M, Process => Show'Access);

   C := M.First;
   M.Delete (Position => C);
   M.Delete_First (Count => 1);
   M.Delete_Last (Count => 1);
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));
   Lists.Iterate (Container => M, Process => Show'Access);

   N.Clear;
   N.Append (New_Item => "x");
   N.Append (New_Item => "yy");
   C := M.First;
   M.Splice (Before => C, Source => N);
   Put_Line (Boolean'Image (N.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (M.Length));
   Lists.Iterate (Container => M, Process => Show'Access);

   L.Clear;
   L.Assign (Source => M);
   Put_Line (Boolean'Image (L = M));
   N.Clear;
   N := Lists.Copy (Source => M);
   Put_Line (Boolean'Image (N = M));
   L.Move (Source => N);
   Put_Line (Boolean'Image (N.Is_Empty));
   Put_Line (Boolean'Image (L = M));

   L.Clear;
   L.Append (New_Item => "zeta");
   L.Append (New_Item => "alpha");
   L.Append (New_Item => "middle");
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => L)));
   Sorting.Sort (Container => L);
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => L)));
   Lists.Iterate (Container => L, Process => Show'Access);

   for P in reverse L.Iterate loop
      Put_Line ("R:" & Lists.Element (Position => P));
   end loop;
   for P in L.Iterate loop
      Put_Line ("F:" & Lists.Element (Position => P));
   end loop;
   for Elem of L loop
      Put_Line ("O:" & Elem);
   end loop;

   L.Clear;
   L.Append (New_Item => "aa");
   L.Append (New_Item => "bb");
   C := L.First;
   declare
      CR : Lists.Constant_Reference_Type := L.Constant_Reference (Position => C);
      RF : Lists.Reference_Type := L.Reference (Position => C);
   begin
      Put_Line ("refs:" & CR.Element.all & ":" & RF.Element.all);
      Put_Line ("index:" & L (C));
      RF.Element.all := "AA";
      Put_Line ("changed:" & Lists.Element (Position => C));
   end;
end Containers_Indefinite_Doubly_Linked_Lists;
