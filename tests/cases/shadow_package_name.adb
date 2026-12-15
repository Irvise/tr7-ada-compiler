with Ada.Text_IO; use Ada.Text_IO;

procedure Shadow_Package_Name is
   package P is
      type Priv (D : Integer) is private;
      function Make (D, Comp : Integer) return Priv;
      function Get_A (P : Priv) return Integer;
   private
      type Priv (D : Integer) is record
         Comp : Integer;
      end record;
   end P;

   package body P is
      function Make (D, Comp : Integer) return Priv is
      begin
         return (D => D, Comp => Comp);
      end Make;

      function Get_A (P : Priv) return Integer is
      begin
         return P.Comp;
      end Get_A;
   end P;
begin
   Put_Line (Integer'Image (P.Get_A (P.Make (1, 42))));
end Shadow_Package_Name;
