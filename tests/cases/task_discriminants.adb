with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Discriminants is
   Global : Integer := 0;

   task type T (D : Natural) is
      entry E;
   end T;

   task body T is
   begin
      accept E do
         Global := T.D;
      end E;
   end T;

   type Arr is array (1 .. 2) of T (4);
   type Rec is record
      X : T (7);
   end record;

   function Make return T is
   begin
      return R : T (9);
   end Make;
begin
   declare
      X : T (5);
   begin
      X.E;
      Put_Line (Integer'Image (Global));
   end;
   declare
      A : Arr;
   begin
      A (1).E;
      Put_Line (Integer'Image (Global));
      A (2).E;
      Put_Line (Integer'Image (Global));
   end;
   declare
      R : Rec;
   begin
      R.X.E;
      Put_Line (Integer'Image (Global));
   end;
   Make.E;
   Put_Line (Integer'Image (Global));
end Task_Discriminants;
