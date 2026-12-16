with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
procedure Controlled_Initialization is
   type C is new Ada.Finalization.Controlled with record
      V : Integer := 0;
   end record;
   procedure Initialize (X : in out C);
   procedure Adjust (X : in out C);
   procedure Finalize (X : in out C);
   procedure Initialize (X : in out C) is begin Put_Line("init " & Integer'Image(X.V)); end;
   procedure Adjust (X : in out C) is begin X.V := X.V + 100; Put_Line("adjust " & Integer'Image(X.V)); end;
   procedure Finalize (X : in out C) is begin Put_Line("final " & Integer'Image(X.V)); end;
   function Make return C is
      R : C := (Ada.Finalization.Controlled with V => 8);
   begin
      Put_Line("make");
      return R;
   end Make;
   A : C;
   B : C := A;
   D : C := (Ada.Finalization.Controlled with V => 5);
   F : C := Make;
   function Make2 return C is
      R : C := (Ada.Finalization.Controlled with V => 20);
   begin
      return R;
   end Make2;
begin
   Put_Line("main A=" & Integer'Image(A.V) & " B=" & Integer'Image(B.V) & " D=" & Integer'Image(D.V) & " F=" & Integer'Image(F.V));
   declare
      G : C := Make2;
   begin
      Put_Line("G=" & Integer'Image(G.V));
   end;
end Controlled_Initialization;
