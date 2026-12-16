with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;

procedure Containers_Vectors is
   package Ints is new Ada.Containers.Vectors
     (Index_Type => Natural, Element_Type => Integer);
   V : Ints.Vector;
   C : Ints.Cursor;
begin
   Put_Line (Boolean'Image (V.Is_Empty));
   Put_Line (Integer'Image (Integer (V.Length)));

   V.Append (5);
   V.Append (New_Item => 7);
   V.Prepend (3);
   Put_Line (Integer'Image (Integer (V.Length)));
   Put_Line (Integer'Image (V.First_Element));
   Put_Line (Integer'Image (V.Last_Element));
   Put_Line (Integer'Image (Integer (V.First_Index)));
   Put_Line (Integer'Image (Integer (V.Last_Index)));

   C := V.First;
   Put_Line (Integer'Image (Ints.Element (C)));
   Put_Line (Integer'Image (Ints.Element (V, 1)));
   Put_Line (Integer'Image (V.Element (Index => 2)));
   C := Ints.Next (C);
   Put_Line (Integer'Image (Ints.Element (Position => C)));

   V.Replace_Element (Index => 1, New_Item => 9);
   V.Replace_Element (Position => V.First, New_Item => 4);
   Put_Line (Integer'Image (V.Element (Index => 0)));
   Put_Line (Integer'Image (V.Element (Index => 1)));

   V.Insert (Before => V.Last, New_Item => 11);
   V.Insert (Before => Ints.No_Element, New_Item => 13);
   Put_Line (Integer'Image (Integer (V.Length)));
   Put_Line (Integer'Image (V.Element (Index => 3)));
   Put_Line (Integer'Image (V.Element (Index => 4)));

   V.Delete (Index => 1);
   V.Delete_First;
   V.Delete_Last (Count => 1);
   Put_Line (Integer'Image (Integer (V.Length)));
   Put_Line (Integer'Image (V.First_Element));
   Put_Line (Integer'Image (V.Last_Element));

   V.Reverse_Elements;
   Put_Line (Integer'Image (V.First_Element));
   Put_Line (Integer'Image (V.Last_Element));

   C := V.Find (Item => 11);
   Put_Line (Boolean'Image (Ints.Has_Element (C)));
   Put_Line (Boolean'Image (V.Contains (Item => 11)));
   Put_Line (Boolean'Image (V.Contains (Item => 99)));

   declare
      V2 : Ints.Vector;
   begin
      V2 := Ints.Copy (Source => V);
      Put_Line (Integer'Image (Integer (V2.Length)));
      V2.Clear;
      Put_Line (Boolean'Image (V2.Is_Empty));
      Put_Line (Boolean'Image (V.Is_Empty));
   end;
end Containers_Vectors;
