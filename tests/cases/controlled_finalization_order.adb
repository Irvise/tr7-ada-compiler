with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Finalization_Order is
   type A_Type is new Ada.Finalization.Controlled with null record;
   procedure Initialize (X : in out A_Type);
   procedure Finalize (X : in out A_Type);

   type B_Type is new Ada.Finalization.Controlled with null record;
   procedure Initialize (X : in out B_Type);
   procedure Finalize (X : in out B_Type);

   procedure Initialize (X : in out A_Type) is
   begin
      Put_Line ("init A");
   end Initialize;
   procedure Finalize (X : in out A_Type) is
   begin
      Put_Line ("final A");
   end Finalize;
   procedure Initialize (X : in out B_Type) is
   begin
      Put_Line ("init B");
   end Initialize;
   procedure Finalize (X : in out B_Type) is
   begin
      Put_Line ("final B");
   end Finalize;

   type Rec is record
      A : A_Type;
      B : B_Type;
   end record;

   type C is new Ada.Finalization.Controlled with record
      V : Integer := 0;
   end record;
   procedure Initialize (X : in out C);
   procedure Adjust (X : in out C);
   procedure Finalize (X : in out C);

   type Whole is new Ada.Finalization.Controlled with record
      P : C;
   end record;
   procedure Initialize (X : in out Whole);
   procedure Adjust (X : in out Whole);
   procedure Finalize (X : in out Whole);

   type C_Array is array (1 .. 3) of C;
   Counter : Integer := 0;
   E : exception;

   procedure Initialize (X : in out C) is
   begin
      X.V := Counter;
      Counter := Counter + 1;
      Put_Line ("init C" & Integer'Image (X.V));
   end Initialize;
   procedure Adjust (X : in out C) is
   begin
      Put_Line ("adjust C" & Integer'Image (X.V));
   end Adjust;
   procedure Finalize (X : in out C) is
   begin
      Put_Line ("final C" & Integer'Image (X.V));
   end Finalize;

   procedure Initialize (X : in out Whole) is
   begin
      Put_Line ("init Whole");
   end Initialize;
   procedure Adjust (X : in out Whole) is
   begin
      Put_Line ("adjust Whole");
   end Adjust;
   procedure Finalize (X : in out Whole) is
   begin
      Put_Line ("final Whole");
   end Finalize;

   function Return_Function (N : Integer) return Integer is
      Local : C := (Ada.Finalization.Controlled with V => N);
   begin
      return 10 / N;
   end Return_Function;

   procedure Raise_Inside is
      Local : C := (Ada.Finalization.Controlled with V => 7);
   begin
      raise E;
   end Raise_Inside;

   W : Whole;
begin
   Put_Line ("start");
   declare
      R : Rec;
   begin
      Put_Line ("inner record");
   end;
   declare
      Arr : C_Array;
   begin
      Put_Line ("inner array");
   end;
   Put_Line ("return " & Integer'Image (Return_Function (2)));
   begin
      declare
         Local : C := (Ada.Finalization.Controlled with V => 9);
      begin
         Put_Line ("raising block");
         raise E;
      end;
   exception
      when E => Put_Line ("caught block");
   end;
   begin
      Raise_Inside;
   exception
      when E => Put_Line ("caught procedure");
   end;
   Put_Line ("end");
end Controlled_Finalization_Order;
