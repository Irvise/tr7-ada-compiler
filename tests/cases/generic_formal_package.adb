with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Formal_Package is
   generic
      X : Integer;
   package Base is
      function Get return Integer;
   end Base;
   package body Base is
      function Get return Integer is
      begin
         return X;
      end Get;
   end Base;
   generic
      with package P is new Base (<>);
   package Wrapper is
      function Value return Integer;
   end Wrapper;
   package body Wrapper is
      function Value return Integer is
      begin
         return P.Get + 1;
      end Value;
   end Wrapper;
   package B is new Base (10);
   package W is new Wrapper (P => B);
begin
   Put_Line (Integer'Image (W.Value));
end Generic_Formal_Package;
