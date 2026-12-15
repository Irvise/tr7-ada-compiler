procedure Private_Member is
   package P is
      X : Integer := 1;
   private
      Hidden : Integer := 2;
   end P;
   package body P is
   begin
      Hidden := 3;
   end P;
begin
   if P.Hidden = 2 then
      null;
   end if;
end Private_Member;
