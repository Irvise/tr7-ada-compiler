with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Discriminated_Controlled_Extension is
   package Base is
      type Global (Tag : Character) is new Ada.Finalization.Controlled
        with null record;
      procedure Initialize (It : in out Global);
      procedure Finalize (It : in out Global);
      Null_Global : Global ('1') :=
        (Ada.Finalization.Controlled with Tag => '1');
   end Base;

   package body Base is
      procedure Initialize (It : in out Global) is
      begin
         Put_Line ("init" & It.Tag);
      end Initialize;
      procedure Finalize (It : in out Global) is
      begin
         Put_Line ("final" & It.Tag);
      end Finalize;
   end Base;

   package Mid is
      type Global is abstract new Ada.Finalization.Controlled with record
         Tag : Character := 'M';
      end record;
      procedure Initialize (It : in out Global);
      procedure Finalize (It : in out Global);
   end Mid;

   package body Mid is
      procedure Initialize (It : in out Global) is
      begin
         Put_Line ("init" & It.Tag);
      end Initialize;
      procedure Finalize (It : in out Global) is
      begin
         Put_Line ("final" & It.Tag);
      end Finalize;
   end Mid;

   -- Deliberately reuse the parent's local type name in another package.
   package Derived is
      type Global is new Mid.Global with null record;
   end Derived;

   type Pair is record
      A : Base.Global ('A');
      B : Base.Global ('B');
   end record;

   G : Base.Global ('G');
   H : Derived.Global;
begin
   Put_Line ("body");
   Base.Initialize (Base.Null_Global);
   declare
      P : Pair;
   begin
      Put_Line ("inner " & P.A.Tag & P.B.Tag);
   end;
end Discriminated_Controlled_Extension;
