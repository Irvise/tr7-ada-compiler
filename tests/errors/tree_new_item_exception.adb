with Ada.Containers.Multiway_Trees;
procedure Tree_New_Item_Exception is
   package Trees is new Ada.Containers.Multiway_Trees (Integer);
   use Trees;
   T : Trees.Tree;
   R : Trees.Cursor := Root (T);
   Z : Integer := 0;
begin
   Append_Child (T, R, 1 / Z);
end Tree_New_Item_Exception;
