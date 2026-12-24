with Ada.Text_IO; use Ada.Text_IO;
procedure Derived_Task_Conversion is
   task type T is
      entry E (X : out Integer);
   end T;
   type D is new T;
   task body T is
   begin
      accept E (X : out Integer) do
         X := 7;
      end E;
   end T;
   A : T;
   procedure P (B : D) is
      R : Integer := 0;
   begin
      Put_Line (Boolean'Image (B'Callable));
      B.E (R);
      Put_Line (Integer'Image (R));
      delay 0.01;
      Put_Line (Boolean'Image (B'Terminated));
   end P;
begin
   P (D (A));
end Derived_Task_Conversion;
