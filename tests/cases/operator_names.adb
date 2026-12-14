with Ada.Text_IO; use Ada.Text_IO;

procedure Operator_Names is

   package P is
      type T is range -100 .. 100;
      function "+" (X : T) return T;
      function "+" (X, Y : T) return T;
      function Inc (X : T) return T;
      generic
         type G is range <>;
      function Generic_Inc (X : G) return G;
   end P;

   use P;

   package body P is
      function "+" (X : T) return T is
      begin
         return X + T (1);
      end "+";

      function "+" (X, Y : T) return T is
      begin
         return T (Integer (X) + Integer (Y));
      end "+";

      function Inc (X : T) return T is
      begin
         return X + T (1);
      end Inc;

      function Generic_Inc (X : G) return G is
      begin
         return X + G (1);
      end Generic_Inc;
   end P;

   type NT is new T;
   function "+" is new Generic_Inc (NT);
   function Inc_Renamed (X : NT) return NT renames Inc;

   A : NT := +0;
   B : NT := A + 2;
   C : NT := Inc_Renamed (A);

begin
   Put_Line (Integer'Image (Integer (A)));
   Put_Line (Integer'Image (Integer (B)));
   Put_Line (Integer'Image (Integer (C)));
end Operator_Names;
