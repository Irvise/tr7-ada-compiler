with Ada.Text_IO; use Ada.Text_IO;
procedure Access_All_Aliased is
   type Int_Ptr is access all Integer;
   type Int_Arr is array (1 .. 2) of aliased Integer;
   type Int_Rec is record
      X : aliased Integer := 7;
   end record;
   A : Int_Arr := (1, 2);
   R : Int_Rec;
   P : Int_Ptr := null;
begin
   Put_Line (Integer'Image (A (1) + R.X));
   if P = null then
      Put_Line ("null");
   end if;
end Access_All_Aliased;
