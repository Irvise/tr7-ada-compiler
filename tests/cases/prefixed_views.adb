with Ada.Text_IO; use Ada.Text_IO;

procedure Prefixed_Views is
   package PV is
      type T is tagged record
         Data : Integer := 5;
      end record;
      procedure Add (X : in out T; V : Integer);
      function Value (X : T) return Integer;
      type TP is access all T;
   end PV;

   package body PV is
      procedure Add (X : in out T; V : Integer) is
      begin
         X.Data := X.Data + V;
      end Add;
      function Value (X : T) return Integer is
      begin
         return X.Data;
      end Value;
   end PV;

   O : aliased PV.T;
   P : PV.TP := O'Access;
   function My_Value return Integer renames O.Value;

   generic
      with function Get return Integer;
      with procedure Set (V : Integer);
   procedure Check;

   procedure Check is
   begin
      Set (11);
      Put_Line (Integer'Image (Get));
   end Check;

   procedure Run is new Check (O.Value, O.Add);
begin
   O.Add (3);
   Put_Line (Integer'Image (O.Value) & "," & Integer'Image (My_Value));
   P.Add (4);
   Put_Line (Integer'Image (P.Value));
   Run;
end Prefixed_Views;
