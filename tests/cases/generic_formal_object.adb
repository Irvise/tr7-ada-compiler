with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Formal_Object is
   generic
      X : Integer;
      type T is range <>;
   package GP is
      function Get return Integer;
      function Bump (Y : T) return T;
   end GP;
   package body GP is
      function Get return Integer is
      begin
         return X;
      end Get;
      function Bump (Y : T) return T is
      begin
         return Y + T (X);
      end Bump;
   end GP;
   package P is new GP (3, Integer);
begin
   Put_Line (Integer'Image (P.Get));
   Put_Line (Integer'Image (Integer (P.Bump (4))));
end Generic_Formal_Object;
