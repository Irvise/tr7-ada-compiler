with Ada.Text_IO; use Ada.Text_IO;

procedure Slice_Lvalue_Chain is
   type Rec is record
      A : Integer;
      B : Boolean;
   end record;
   type Arr is array (1 .. 2) of Rec;

   X : Arr := ((1, True), (2, False));
   S : String := "ABCDEFG";
   V : Integer := 2;

   procedure Set_Char (C : in out Character) is
   begin
      C := 'Y';
   end Set_Char;
begin
   X (2).A := 9;
   if X = ((1, True), (9, False)) then
      Put_Line ("record-ok");
   end if;
   S (3 .. 6) (V + 4) := 'W';
   Put_Line (S);
   Set_Char (S (3 .. 6) (V + 4));
   Put_Line (S);
end Slice_Lvalue_Chain;
