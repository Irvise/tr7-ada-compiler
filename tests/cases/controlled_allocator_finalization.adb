with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
with Ada.Unchecked_Deallocation;

procedure Controlled_Allocator_Finalization is
   type C (Tag : Character) is new Ada.Finalization.Controlled
     with null record;
   procedure Finalize (X : in out C);
   procedure Finalize (X : in out C) is
   begin
      Put_Line ("final" & X.Tag);
   end Finalize;

   Oops : exception;

   procedure Retained_Allocation is
      type Acc is access C;
      P : Acc;
      procedure Allocate is
         Q : Acc;
      begin
         Q := new C ('A');
         P := Q;
      end Allocate;
   begin
      Allocate;
      Put_Line ("retained");
   end Retained_Allocation;

   procedure Deallocation is
      type Acc is access C;
      procedure Free is new Ada.Unchecked_Deallocation (C, Acc);
      P : Acc := new C ('B');
      Q : Acc;
   begin
      Put_Line ("before free");
      Free (P);
      Put_Line ("after free");
      Q := new C ('C');
   end Deallocation;

   procedure Raise_Allocated is
      type Acc is access C;
      P : Acc := new C ('D');
   begin
      Put_Line ("raising");
      raise Oops;
   end Raise_Allocated;
begin
   Retained_Allocation;
   Deallocation;
   begin
      Raise_Allocated;
   exception
      when Oops => Put_Line ("caught");
   end;
   Put_Line ("end");
end Controlled_Allocator_Finalization;
