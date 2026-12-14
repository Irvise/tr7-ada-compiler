with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Subprogram_Formal is
   function Add_One (X : Integer) return Integer is
   begin
      return X + 1;
   end Add_One;
   function Twice (X : Integer) return Integer is
   begin
      return X * 2;
   end Twice;
   generic
      with function F (X : Integer) return Integer;
   package GP is
      function Run (X : Integer) return Integer;
   end GP;
   package body GP is
      function Run (X : Integer) return Integer is
      begin
         return F (X) + F (1);
      end Run;
   end GP;
   package P1 is new GP (F => Add_One);
   package P2 is new GP (Twice);
   V : Integer := P1.Run (10) + P2.Run (10);
begin
   Put_Line (Integer'Image (P1.Run (10)));
   Put_Line (Integer'Image (P2.Run (10)));
   Put_Line (Integer'Image (V));
end Generic_Subprogram_Formal;
