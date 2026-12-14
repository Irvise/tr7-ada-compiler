with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Assignment is

   package P is
      type C is new Ada.Finalization.Controlled with record
         V : Integer := 0;
      end record;
      procedure Initialize (X : in out C);
      procedure Adjust (X : in out C);
      procedure Finalize (X : in out C);
   end P;

   package body P is
      procedure Initialize (X : in out C) is
      begin
         Put_Line ("initialize");
      end Initialize;

      procedure Adjust (X : in out C) is
      begin
         Put_Line ("adjust");
      end Adjust;

      procedure Finalize (X : in out C) is
      begin
         Put_Line ("finalize");
      end Finalize;
   end P;

   A, B : P.C;

begin
   Put_Line ("main");
   B.V := 1;
   A := B;
   Put_Line (Integer'Image (A.V));
end Controlled_Assignment;
