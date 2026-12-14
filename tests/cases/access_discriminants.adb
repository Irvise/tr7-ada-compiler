with Ada.Text_IO; use Ada.Text_IO;

procedure Access_Discriminants is

   type Shape_Kind is (Circle, Square);

   type Shape (K : Shape_Kind := Circle; N : Natural := 1) is
      record
         Id : Integer;
         case K is
            when Circle =>
               Radius : Integer := 1;
            when Square =>
               Side : Integer := 2;
         end case;
      end record;

   type Shape_Ref is access Shape;

   package Hidden_Pkg is
      type Hidden is private;
      type Hidden_Ref is access Hidden;
      function Make (V : Integer) return Hidden_Ref;
      function Get (R : Hidden_Ref) return Integer;
   private
      type Hidden is record
         Value : Integer;
      end record;
   end Hidden_Pkg;

   package body Hidden_Pkg is
      function Make (V : Integer) return Hidden_Ref is
      begin
         return new Hidden'(Value => V);
      end Make;

      function Get (R : Hidden_Ref) return Integer is
      begin
         return R.Value;
      end Get;
   end Hidden_Pkg;

   P : Shape_Ref := new Shape'(Circle, 3, 7, 42);
   Q : Shape_Ref := P;
   H : Hidden_Pkg.Hidden_Ref := Hidden_Pkg.Make (9);

begin
   Put_Line (Integer'Image (P.Id));
   Put_Line (Boolean'Image (P.K = Circle));
   Put_Line (Integer'Image (P.Radius));
   Put_Line (Boolean'Image (Q = P));
   Q.Id := 11;
   Put_Line (Integer'Image (P.Id));
   Put_Line (Boolean'Image (Q = null));
   Put_Line (Integer'Image (Hidden_Pkg.Get (H)));
end Access_Discriminants;
