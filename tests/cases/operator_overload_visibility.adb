with Ada.Text_IO; use Ada.Text_IO;
procedure Operator_Overload_Visibility is
   type D is new Integer range -100 .. 100;
   package Ops is
      function "+" (A, B : Integer) return Integer;
      function "+" (A, B : D) return D;
      function "<" (A, B : Integer) return Boolean;
   end Ops;
   package body Ops is
      function "+" (A, B : Integer) return Integer is
      begin
         return -999;
      end "+";
      function "+" (A, B : D) return D is
      begin
         return D (Standard."+" (Integer (A), Integer (B)));
      end "+";
      function "<" (A, B : Integer) return Boolean is
      begin
         return False;
      end "<";
   end Ops;
   X : D := 3;
   Y : D;
   I : Integer := 1;
   use Ops;
begin
   Y := X + 1;
   Put_Line (Integer'Image (Integer (Y)));
   Put_Line (Integer'Image (I + 2));
   Put_Line (Boolean'Image (I + 2 < 10));
end Operator_Overload_Visibility;
