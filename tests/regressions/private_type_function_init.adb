with Ada.Text_IO;

procedure Private_Type_Function_Init is
   package P is
      type T is private;
      function Make (V : Integer) return T;
      function Get (X : T) return Integer;
   private
      type T is range 1 .. 10;
      function Make (V : Integer) return T is (T (V));
      function Get (X : T) return Integer is (Integer (X));
   end P;

   C : P.T := P.Make (3);
begin
   Ada.Text_IO.Put_Line (Integer'Image (P.Get (C)));
end Private_Type_Function_Init;
