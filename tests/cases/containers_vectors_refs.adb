with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;

procedure Containers_Vectors_Refs is
   package Ints is new Ada.Containers.Vectors
     (Index_Type => Natural, Element_Type => Integer);
   V : Ints.Vector;
   C : Ints.Cursor;
   Total : Integer := 0;
begin
   V.Append (10);
   V.Append (20);
   V.Append (30);

   V (0) := 5;
   Put_Line (Integer'Image (V.Element (Index => 1)));

   declare
      R : Ints.Reference_Type := V.Reference (Index => 1);
      CR : Ints.Constant_Reference_Type :=
        V.Constant_Reference (Position => V.First);
   begin
      R.Element.all := 25;
      Put_Line (Integer'Image (CR.Element.all));
   end;

   Put_Line (Integer'Image (V.Element (Index => 1)));

   for E of V loop
      Total := Total + E;
   end loop;
   Put_Line (Integer'Image (Total));

   Total := 0;
   for E of reverse V loop
      Total := Total * 10 + E;
   end loop;
   Put_Line (Integer'Image (Total));

   Total := 0;
   for C in V.Iterate loop
      Total := Total + V (C);
   end loop;
   Put_Line (Integer'Image (Total));
end Containers_Vectors_Refs;
