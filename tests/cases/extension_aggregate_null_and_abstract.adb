with Ada.Text_IO; use Ada.Text_IO;

procedure Extension_Aggregate_Null_And_Abstract is
   package P is
      type Base is abstract tagged record
         A : Integer := 1;
      end record;
      type Null_Derived is new Base with null record;
      type Abs_Ext is abstract new Base with private;
      function Val (X : Abs_Ext) return Integer;
   private
      type Abs_Ext is abstract new Base with record
         C : Integer := 5;
      end record;
   end P;
   package body P is
      function Val (X : Abs_Ext) return Integer is
      begin
         return X.A + X.C;
      end Val;
   end P;
   N : P.Null_Derived := (P.Base with null record);
begin
   Put_Line (Integer'Image (N.A));
end Extension_Aggregate_Null_And_Abstract;
