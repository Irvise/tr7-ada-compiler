with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Maps;

procedure Containers_Ordered_Maps is
   package Maps is new Ada.Containers.Ordered_Maps (Integer, Integer);
   M : Maps.Map;
   C : Maps.Cursor;
   Total : Integer := 0;
   Inserted : Boolean := False;

   procedure Double (Key : Integer; Elem : in out Integer) is
   begin
      Elem := Elem * 2;
   end Double;
begin
   Put_Line (Boolean'Image (M.Is_Empty));
   M.Insert (3, 30);
   M.Insert (1, 10);
   M.Insert (2, 20);
   Put_Line (Integer'Image (Integer (M.Length)));
   Put_Line (Integer'Image (M.First_Key) & ":" &
             Integer'Image (M.First_Element));
   Put_Line (Integer'Image (M.Last_Key) & ":" &
             Integer'Image (M.Last_Element));
   Put_Line (Boolean'Image (M.Contains (2)));
   Put_Line (Boolean'Image (M.Contains (9)));

   C := M.Find (2);
   Put_Line (Integer'Image (Maps.Element (Position => C)));
   C := M.Floor (2);
   Put_Line (Integer'Image (Maps.Key (C)));
   C := M.Ceiling (3);
   Put_Line (Integer'Image (Maps.Key (C)));

   M.Insert (Key => 2, New_Item => 99, Position => C, Inserted => Inserted);
   Put_Line (Boolean'Image (Inserted));
   M.Include (4, 40);
   M.Replace (1, 11);
   M.Delete (Key => 3);
   M.Exclude (99);
   Put_Line (Integer'Image (Integer (M.Length)));

   C := M.First;
   M.Update_Element (C, Double'Access);

   for Cur in M.Iterate loop
      Total := Total * 10 + Maps.Key (Cur);
   end loop;
   Put_Line (Integer'Image (Total));

   Total := 0;
   for E of M loop
      Total := Total + E;
   end loop;
   Put_Line (Integer'Image (Total));

   declare
      N : Maps.Map := Maps.Copy (Source => M);
   begin
      N.Delete_First;
      Put_Line (Integer'Image (Integer (N.Length)) & ":" &
                Integer'Image (Integer (M.Length)));
      M.Move (N);
      Put_Line (Integer'Image (Integer (N.Length)) & ":" &
                Integer'Image (Integer (M.Length)));
   end;

   declare
      R : Maps.Reference_Type := M.Reference (Key => 2);
      CR : Maps.Constant_Reference_Type :=
        M.Constant_Reference (Position => M.First);
   begin
      R.Element.all := 200;
      Put_Line (Integer'Image (CR.Element.all));
   end;
   M (2) := 201;
   Put_Line (Integer'Image (M (2)));

   C := M.Floor (99);
   Put_Line (Integer'Image (Maps.Key (C)));
   C := M.Ceiling (0);
   Put_Line (Integer'Image (Maps.Key (C)));
   M.Clear;
   Put_Line (Boolean'Image (M.Is_Empty));
end Containers_Ordered_Maps;
