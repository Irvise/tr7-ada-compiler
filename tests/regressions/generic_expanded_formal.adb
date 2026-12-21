with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Expanded_Formal is
   generic
      S : Integer;
   function M return Integer;
   function M return Integer is
      T : Integer := M.S;
   begin
      return T;
   end M;
   function F1 is new M (4);
begin
   Put_Line (Integer'Image (F1));
end Generic_Expanded_Formal;
