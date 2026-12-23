with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Ordered_Sets;
procedure Container_Cursor_Stability is
   package Maps is new Ada.Containers.Ordered_Maps (Integer, Integer);
   package Sets is new Ada.Containers.Ordered_Sets (Integer);
   use type Maps.Cursor;
   use type Sets.Cursor;
   Map : Maps.Map;
   MC : Maps.Cursor;
   Set : Sets.Set;
   SC : Sets.Cursor;
begin
   Map.Insert (1, 10);
   Map.Insert (2, 20);
   Map.Insert (3, 30);
   MC := Map.Find (2);
   Map.Delete (1);
   Put_Line (Integer'Image (Maps.Key (MC)) & ":" &
             Integer'Image (Maps.Element (MC)));
   Set.Insert (1);
   Set.Insert (3);
   SC := Set.Find (3);
   Set.Replace_Element (SC, 0);
   Put_Line (Boolean'Image (Set.Contains (0)) & ":" &
             Boolean'Image (Set.Contains (3)));
   Put_Line (Integer'Image (Integer (Set.First_Element)));
end Container_Cursor_Stability;
