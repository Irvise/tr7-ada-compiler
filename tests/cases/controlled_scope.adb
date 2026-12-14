with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Scope is

   package P is
      type C is new Ada.Finalization.Controlled with null record;
      procedure Initialize (X : in out C);
      procedure Adjust (X : in out C);
      procedure Finalize (X : in out C);
   end P;

   package body P is
      procedure Initialize (X : in out C) is
      begin Put_Line ("initialize"); end Initialize;
      procedure Adjust (X : in out C) is
      begin Put_Line ("adjust"); end Adjust;
      procedure Finalize (X : in out C) is
      begin Put_Line ("finalize"); end Finalize;
   end P;

begin
   declare
      A : P.C;
   begin
      Put_Line ("inner");
   end;
   Put_Line ("outer");
end Controlled_Scope;
