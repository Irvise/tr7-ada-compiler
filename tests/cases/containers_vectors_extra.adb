with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;

procedure Containers_Vectors_Extra is
   package Ints is new Ada.Containers.Vectors
     (Index_Type => Natural, Element_Type => Integer);
   package Sorting is new Ints.Generic_Sorting ("<" => ">");
   use type Ints.Vector;

   V, W : Ints.Vector;
   C : Ints.Cursor;
   A : constant Integer := 4;
   B : constant Integer := 5;
begin
   V.Append (1);
   V.Append (3);
   V.Append (2);
   Sorting.Sort (Container => V);
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => V)));
   Put_Line (Integer'Image (V.First_Element));
   Put_Line (Integer'Image (V.Last_Element));

   W.Assign (Source => V);
   Sorting.Merge (Source => W, Target => V);
   Put_Line (Integer'Image (Integer (V.Length)));
   Put_Line (Boolean'Image (W.Is_Empty));

   V := Ints.To_Vector (Length => 3, New_Item => 7);
   V.Set_Length (Length => 4);
   Put_Line (Integer'Image (Integer (V.Length)));
   V.Insert_Space (Before => Ints.No_Element, Count => 2, Position => C);
   Put_Line (Integer'Image (Integer (V.Length)));
   V.Clear;
   V.Append (9);

   declare
      V3 : Ints.Vector := A & B;
   begin
      V3.Append_Vector (New_Item => V);
      Put_Line (Integer'Image (Integer (V3.Length)));
      Put_Line (Integer'Image (V3.First_Element));
      Put_Line (Integer'Image (V3.Last_Element));
      V3.Swap (I => V3.First_Index, J => V3.Last_Index);
      Put_Line (Integer'Image (V3.First_Element));
   end;
end Containers_Vectors_Extra;
