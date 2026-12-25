with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Default_Subprogram_Visibility is
   function NEXT (X : Integer) return Integer is
   begin
      return X + 1;
   end NEXT;
   generic
      with function F (X : Integer) return Integer is NEXT;
      with function G (X : Integer) return Integer is <>;
   package P is
      function First return Integer;
   end P;
   package body P is
      function First return Integer is
      begin
         return F (0) * 100 + G (0);
      end First;
   end P;
   generic
      with function ADD (X, Y : Integer) return Integer is Standard."+";
   package Q is
      function Value (X, Y : Integer) return Integer;
   end Q;
   package body Q is
      function Value (X, Y : Integer) return Integer is
      begin
         return ADD (X, Y);
      end Value;
   end Q;
begin
   declare
      function NEXT (X : Integer) return Integer is
      begin
         return X + 7;
      end NEXT;
      function F (X : Integer) return Integer is
      begin
         return 1;
      end F;
      function G (X : Integer) return Integer is
      begin
         return 2;
      end G;
      package I is new P;
      function "+" (X, Y : Integer) return Integer is
      begin
         return 999;
      end "+";
      package J is new Q;
   begin
      Put_Line (Integer'Image (I.First));
      Put_Line (Integer'Image (J.Value (2, 3)));
   end;
end Generic_Default_Subprogram_Visibility;
