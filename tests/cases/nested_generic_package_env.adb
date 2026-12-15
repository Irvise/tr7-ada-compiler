with Ada.Text_IO; use Ada.Text_IO;

procedure Nested_Generic_Package_Env is
   package P is
      type T is private;
      DC : constant T;
      generic
      package PP is
      end PP;
   private
      type T is new Integer;
      DC : constant T := -1;
   end P;

   procedure Q (X : IN OUT P.T) is
   begin
      X := P.DC;
   end Q;

   generic
      Y : IN OUT P.T;
   package CALL is
   end CALL;

   package body CALL is
   begin
      Q (Y);
   end CALL;

   package body P is
      Z : T range 0 .. 1 := 0;
      package body PP is
         package CALL_Q is new CALL (Z);
      end PP;
   end P;
begin
   begin
      declare
         package C is new P.PP;
      begin
         Put_Line ("unexpected");
      end;
   exception
      when Constraint_Error => Put_Line ("constraint");
   end;
end Nested_Generic_Package_Env;
