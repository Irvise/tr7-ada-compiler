with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Vectors;

procedure Containers_Indefinite_Vectors is
   package Vecs is new Ada.Containers.Indefinite_Vectors
     (Index_Type => Natural, Element_Type => String);
   package Sorting is new Vecs.Generic_Sorting ("<" => ">");

   use type Vecs.Cursor;
   use type Vecs.Vector;
   use type Ada.Containers.Count_Type;

   V, W, X : Vecs.Vector;
   C, D : Vecs.Cursor;
   Idx : Natural;

   procedure Bump (Item : in out String) is
   begin
      Item (Item'First) := Character'Succ (Item (Item'First));
   end Bump;

   procedure Show (P : in Vecs.Cursor) is
   begin
      Put_Line ("I:" & Vecs.Element (Position => P));
   end Show;

begin
   V.Reserve_Capacity (Capacity => 8);
   Put_Line (Boolean'Image (V.Capacity >= 8));
   Put_Line (Boolean'Image (V = Vecs.Empty_Vector));
   Put_Line (Boolean'Image (V.Is_Empty));
   Put_Line (Ada.Containers.Count_Type'Image (V.Length));
   Put_Line (Integer'Image (V.Last_Index));
   Put_Line (Integer'Image (Vecs.No_Index));

   V.Append (New_Item => "alpha");
   V.Append (New_Item => "bb");
   V.Prepend (New_Item => "c");
   V.Append (New_Item => "dddd");

   Put_Line (Ada.Containers.Count_Type'Image (V.Length));
   Put_Line (Integer'Image (V.First_Index));
   Put_Line (Integer'Image (V.Last_Index));
   C := V.First;
   Put_Line ("first:" & Vecs.Element (Position => C));
   Put_Line ("last:" & V.Last_Element);
   Put_Line ("idx:" & V.Element (Index => 2));

   C := V.To_Cursor (Index => 1);
   Put_Line (Integer'Image (Vecs.To_Index (Position => C)));
   Put_Line (Boolean'Image (Vecs.Has_Element (C)));
   D := Vecs.Next (Position => C);
   Put_Line ("next:" & Vecs.Element (Position => D));
   D := Vecs.Previous (Position => D);
   Put_Line ("prev:" & Vecs.Element (Position => D));

   C := V.First;
   Vecs.Insert (Container => V, Before => C, New_Item => "inserted");
   Put_Line (Ada.Containers.Count_Type'Image (V.Length));
   Put_Line ("inserted:" & V.Element (Index => 0));

   C := Vecs.Find (Container => V, Item => "bb");
   V.Replace_Element (Position => C, New_Item => "very-long-b");
   Put_Line ("replaced:" & Vecs.Element (Position => C));

   C := Vecs.Find (Container => V, Item => "alpha");
   V.Update_Element (Position => C, Process => Bump'Access);
   Put_Line ("updated:" & Vecs.Element (Position => C));
   Put_Line (Boolean'Image (V.Contains (Item => "blpha")));
   Put_Line (Boolean'Image (V.Contains (Item => "missing")));

   Idx := V.Find_Index (Item => "dddd");
   Put_Line (Integer'Image (Idx));
   C := V.Reverse_Find (Item => "c");
   Put_Line ("rfind:" & Vecs.Element (Position => C));
   Idx := V.Reverse_Find_Index (Item => "c");
   Put_Line (Integer'Image (Idx));
   Put_Line (Boolean'Image (Vecs.Find (Container => V, Item => "none") =
                           Vecs.No_Element));

   V.Swap (I => V.First, J => V.Last);
   Put_Line ("swapped-first:" & V.First_Element);
   V.Reverse_Elements;
   Put_Line ("after-reverse:" & V.First_Element);

   X.Clear;
   X.Append (New_Item => "one");
   X.Append (New_Item => "two");
   X.Append (New_Item => "three");
   X.Append (New_Item => "four");
   X.Delete_First;
   X.Delete_Last;
   X.Delete (Index => 0);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));
   Put_Line ("remaining:" & X.First_Element);

   W.Assign (Source => V);
   Put_Line (Boolean'Image (V = W));
   X := Vecs.Copy (Source => V);
   Put_Line (Boolean'Image (V = X));
   W.Clear;
   W.Move (Source => X);
   Put_Line (Boolean'Image (X.Is_Empty));
   Put_Line (Boolean'Image (W = V));

   declare
      Y : Vecs.Vector := Vecs.To_Vector (Length => 3);
   begin
      Put_Line (Ada.Containers.Count_Type'Image (Y.Length));
   end;

   X := Vecs.To_Vector (New_Item => "zz", Length => 3);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));
   Put_Line ("repeat:" & X.Element (Index => 2));
   X.Set_Length (Length => 5);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));
   X.Set_Length (Length => 2);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));
   Put_Line ("kept:" & X.Element (Index => 1));
   X.Insert_Space (Before => X.Last_Index, Count => 2);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));

   X.Clear;
   X.Insert (Before => Vecs.No_Element, New_Item => "zero");
   X.Insert (Before => Vecs.No_Element, New_Item => "one");
   X.Insert (Before => X.First, New_Item => "first");
   Put_Line ("ins-first:" & X.First_Element);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));

   V.Clear;
   V.Append (New_Item => "zeta");
   V.Append (New_Item => "alpha");
   V.Append (New_Item => "middle");
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => V)));
   Sorting.Sort (Container => V);
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => V)));
   Put_Line ("sorted:" & V.First_Element & ":" & V.Last_Element);

   W.Clear;
   W.Append (New_Item => "beta");
   W.Append (New_Item => "gamma");
   Sorting.Sort (Container => W);
   Sorting.Merge (Source => W, Target => V);
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => V)));
   Put_Line (Ada.Containers.Count_Type'Image (V.Length));
   Put_Line (Ada.Containers.Count_Type'Image (W.Length));
   Put_Line ("merge-first:" & V.First_Element);
   Put_Line ("merge-last:" & V.Last_Element);

   Vecs.Iterate (Container => V, Process => Show'Access);
   for P in reverse V.Iterate loop
      Put_Line ("R:" & Vecs.Element (Position => P));
   end loop;

   V.Clear;
   V.Append (New_Item => "aa");
   V.Append (New_Item => "bb");
   V.Append (New_Item => "cc");
   for E of V loop
      Put_Line ("O:" & E);
   end loop;

   C := V.First;
   declare
      CR : Vecs.Constant_Reference_Type := V.Constant_Reference (Position => C);
      RF : Vecs.Reference_Type := V.Reference (Position => C);
   begin
      Put_Line ("refs:" & CR.Element.all & ":" & RF.Element.all);
      Put_Line ("index:" & V (0));
      RF.Element.all := "ZZ";
      Put_Line ("changed:" & V.Element (Index => 0));
   end;

   V.Clear;
   W.Clear;
   V.Append (New_Item => "x");
   V.Append (New_Item => "yy");
   W.Append (New_Item => "zzz");
   X := V & W;
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));
   Put_Line ("concat:" & X.First_Element & ":" & X.Last_Element);
   X.Append_Vector (New_Item => V);
   Put_Line (Ada.Containers.Count_Type'Image (X.Length));
   Put_Line ("append-vec:" & X.Last_Element);
end Containers_Indefinite_Vectors;
