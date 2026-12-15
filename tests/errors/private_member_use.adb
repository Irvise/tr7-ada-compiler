procedure Private_Member_Use is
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
   declare
      use P;
   begin
      if Hidden = 2 then
         null;
      end if;
   end;
end Private_Member_Use;
