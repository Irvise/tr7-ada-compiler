with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Bounded_Ordered_Sets;

procedure Containers_Bounded_Ordered_Sets is
   use type Ada.Containers.Count_Type;
   package Sets is new Ada.Containers.Bounded_Ordered_Sets (Integer);

   function Key_Of (Element : Integer) return Integer is
   begin
      return Element;
   end Key_Of;

   package Keys is new Sets.Generic_Keys
     (Key_Type => Integer,
      Key      => Key_Of);

   S : Sets.Set (Capacity => 2);
   C : Sets.Cursor;
   Inserted : Boolean := True;
begin
   Put_Line (Boolean'Image (S.Is_Empty));
   S.Insert (New_Item => 20);
   S.Insert (New_Item => 10);
   Put_Line (Integer'Image (Integer (S.Length)));
   Put_Line (Integer'Image (S.First_Element) & ":" &
             Integer'Image (S.Last_Element));
   Put_Line (Boolean'Image (S.Contains (Item => 10)));
   C := S.Find (Item => 20);
   Put_Line (Integer'Image (Sets.Element (C)));
   C := S.Floor (Item => 15);
   Put_Line (Integer'Image (Sets.Element (C)));
   C := S.Ceiling (Item => 15);
   Put_Line (Integer'Image (Sets.Element (C)));

   begin
      S.Insert (New_Item => 30);
      Put_Line ("insert no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("insert capacity error");
   end;
   begin
      S.Include (New_Item => 30);
      Put_Line ("include no capacity error");
   exception
      when Ada.Containers.Capacity_Error =>
         Put_Line ("include capacity error");
   end;

   S.Insert (New_Item => 20, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   Keys.Exclude (S, Key => 20);
   Put_Line (Integer'Image (Integer (S.Length)));
   S.Insert (New_Item => 30);
   Put_Line (Integer'Image (S.First_Element) & ":" &
             Integer'Image (S.Last_Element));
   Put_Line (Integer'Image (Keys.Element (S, Key => 30)));

   S.Clear;
   Put_Line (Boolean'Image (S.Is_Empty));
end Containers_Bounded_Ordered_Sets;
