with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Protected_Finalization is
   type C is new Ada.Finalization.Controlled with record
      V : Integer := 0;
   end record;
   procedure Finalize (X : in out C);
   procedure Finalize (X : in out C) is
   begin
      Put_Line ("final" & Integer'Image (X.V));
   end Finalize;

   protected type P_Type is
      procedure Set (V : Integer);
   private
      Item : C;
   end P_Type;

   protected body P_Type is
      procedure Set (V : Integer) is
      begin
         Item.V := V;
      end Set;
   end P_Type;

   task type T is
      entry Start;
   end T;
   task body T is
      Local : C;
   begin
      accept Start;
      Local.V := 7;
   end T;
begin
   Put_Line ("before");
   declare
      O : P_Type;
   begin
      O.Set (5);
   end;
   Put_Line ("after protected");
   declare
      W : T;
   begin
      W.Start;
   end;
   Put_Line ("after task");
end Controlled_Protected_Finalization;
