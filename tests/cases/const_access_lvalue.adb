with Ada.Text_IO; use Ada.Text_IO;

procedure Const_Access_Lvalue is
   type Int_Ptr is access Integer;
   type Rec is record
      Value : Integer;
   end record;
   type Rec_Ptr is access all Rec;

   CI : constant Int_Ptr := new Integer'(1);
   R : aliased Rec := (Value => 2);
   CR : constant Rec_Ptr := R'Access;
begin
   CI.all := CI.all + 10;
   CR.Value := CR.Value + 20;
   Put_Line (Integer'Image (CI.all) & Integer'Image (CR.Value));
end Const_Access_Lvalue;
