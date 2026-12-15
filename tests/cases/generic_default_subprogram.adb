with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Default_Subprogram is
   type Rec (D : Integer := 1) is record
      A : Integer := 42;
   end record;

   function Get_A (R : Rec) return Integer is
   begin
      return R.A;
   end Get_A;

   generic
      type T is (<>);
      type Priv (D : T) is private;
      with function Get_A (P : Priv) return Integer is <>;
   procedure P;

   procedure P is
      V : Priv (T'Val (1));
   begin
      Put_Line (Integer'Image (Get_A (V)));
   end P;

   procedure Proc is new P (Integer, Rec);
begin
   Proc;
end Generic_Default_Subprogram;
