with Ada.Text_IO; use Ada.Text_IO;

procedure Expanded_Name_Direct_Member is
   procedure P is
      X : Integer := 7;
      procedure Q is
      begin
         Put_Line (Integer'Image (P.X));
      end Q;
   begin
      Q;
   end P;
begin
   P;
end Expanded_Name_Direct_Member;
