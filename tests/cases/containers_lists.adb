with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Doubly_Linked_Lists;

procedure Containers_Lists is
   package Ints is new Ada.Containers.Doubly_Linked_Lists (Integer);
   package Sorting is new Ints.Generic_Sorting ("<" => ">");

   L, M : Ints.List;
   C : Ints.Cursor;
begin
   Put_Line (Boolean'Image (L.Is_Empty));
   L.Append (1);
   L.Append (3);
   L.Prepend (2);
   Put_Line (Integer'Image (Integer (L.Length)));
   Put_Line (Integer'Image (L.First_Element));
   Put_Line (Integer'Image (L.Last_Element));

   C := L.First;
   L.Replace_Element (Position => C, New_Item => 4);
   Ints.Next (C);
   Put_Line (Integer'Image (Ints.Element (C)));
   Put_Line (Integer'Image (Ints.Element (Position => L.First)));

   Sorting.Sort (Container => L);
   Put_Line (Boolean'Image (Sorting.Is_Sorted (Container => L)));
   Put_Line (Integer'Image (L.First_Element));
   Put_Line (Integer'Image (L.Last_Element));

   M.Assign (Source => L);
   Sorting.Merge (Source => M, Target => L);
   Put_Line (Integer'Image (Integer (L.Length)));
   Put_Line (Boolean'Image (M.Is_Empty));

   L.Clear;
   L.Append (5);
   L.Append (6);
   C := L.First;
   L.Splice (Before => C, Position => L.Last);
   Put_Line (Integer'Image (L.First_Element));
   Put_Line (Integer'Image (L.Last_Element));
end Containers_Lists;
