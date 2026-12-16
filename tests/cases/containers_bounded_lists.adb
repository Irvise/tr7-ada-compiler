with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Doubly_Linked_Lists;

procedure Containers_Bounded_Lists is
   use type Ada.Containers.Count_Type;
   package Lists is new Ada.Containers.Bounded_Doubly_Linked_Lists (Integer);

   L : Lists.List (Capacity => 2);
   Sum : Integer := 0;
begin
   Put_Line (Boolean'Image (L.Is_Empty));
   L.Append (10);
   L.Append (20);
   Put_Line (Integer'Image (Integer (L.Length)));
   begin
      L.Append (30);
      Put_Line ("no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("list capacity error");
   end;
   L.Delete_First;
   L.Prepend (5);
   Put_Line (Integer'Image (L.First_Element) & ":" &
             Integer'Image (L.Last_Element));

   for C in L.Iterate loop
      Sum := Sum + L (C);
   end loop;
   Put_Line (Integer'Image (Sum));

   declare
      R : Lists.Reference_Type := L.Reference (Position => L.First);
   begin
      R.Element.all := 7;
   end;
   Put_Line (Integer'Image (L.First_Element));

   L.Clear;
   Put_Line (Boolean'Image (L.Is_Empty));
end Containers_Bounded_Lists;
