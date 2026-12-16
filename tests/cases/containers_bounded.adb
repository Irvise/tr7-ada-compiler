with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Vectors;
with Ada.Containers.Bounded_Ordered_Maps;

procedure Containers_Bounded is
   use type Ada.Containers.Count_Type;
   package Vectors is new Ada.Containers.Bounded_Vectors
     (Index_Type => Natural, Element_Type => Integer);
   package Maps is new Ada.Containers.Bounded_Ordered_Maps
     (Key_Type => Integer, Element_Type => Integer);

   V : Vectors.Vector (Capacity => 3);
   M : Maps.Map (Capacity => 2);
   C : Maps.Cursor;
   Inserted : Boolean := False;
begin
   Put_Line (Boolean'Image (V.Is_Empty));
   V.Append (10);
   V.Append (20);
   V.Append (30);
   Put_Line (Integer'Image (Integer (V.Length)));
   begin
      V.Append (40);
      Put_Line ("vector no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("vector capacity error");
   end;
   V.Delete_First;
   V.Append (40);
   Put_Line (Integer'Image (V.First_Element) & ":" &
             Integer'Image (V.Last_Element));

   M.Insert (Key => 2, New_Item => 20);
   M.Insert (Key => 1, New_Item => 10);
   Put_Line (Integer'Image (M.First_Key) & ":" &
             Integer'Image (M.Last_Key));
   begin
      M.Insert (Key => 3, New_Item => 30);
      Put_Line ("map no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("map capacity error");
   end;

   M.Insert (Key => 2, New_Item => 99, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   begin
      M.Include (Key => 3, New_Item => 30);
      Put_Line ("include no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("include capacity error");
   end;
   M.Include (Key => 2, New_Item => 22);
   Put_Line (Integer'Image (M.Element (Key => 2)));
   M.Delete (Key => 1);
   M.Include (Key => 3, New_Item => 30);
   Put_Line (Integer'Image (Integer (M.Length)) & ":" &
             Integer'Image (M.Last_Key));

   V.Clear;
   M.Clear;
   Put_Line (Boolean'Image (V.Is_Empty) & ":" &
             Boolean'Image (M.Is_Empty));
end Containers_Bounded;
