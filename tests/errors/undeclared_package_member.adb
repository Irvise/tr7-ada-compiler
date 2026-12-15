procedure Undeclared_Package_Member is
   package P is
      X : Integer := 1;
   end P;
begin
   if P.Missing = 1 then
      null;
   end if;
end Undeclared_Package_Member;
