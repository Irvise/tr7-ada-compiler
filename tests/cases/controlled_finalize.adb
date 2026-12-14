with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Finalize is

   package P is
      type Global is new Ada.Finalization.Controlled with null record;
      procedure Initialize (X : in out Global);
      procedure Adjust (X : in out Global);
      procedure Finalize (X : in out Global);
   end P;

   package body P is
      procedure Initialize (X : in out Global) is
      begin
         Put_Line ("initialize");
      end Initialize;

      procedure Adjust (X : in out Global) is
      begin
         Put_Line ("adjust");
      end Adjust;

      procedure Finalize (X : in out Global) is
      begin
         Put_Line ("finalize");
      end Finalize;

      Object : Global;
   end P;

begin
   Put_Line ("main");
end Controlled_Finalize;
