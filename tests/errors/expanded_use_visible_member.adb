with Ada.Text_IO; use Ada.Text_IO;
procedure Expanded_Use_Visible_Member is
   package A is
      Z : Integer := 5;
   end A;
   procedure P is
      use A;
      procedure Q is
      begin
         Put_Line (Integer'Image (P.Z));
      end Q;
   begin
      Q;
   end P;
begin
   P;
end Expanded_Use_Visible_Member;
