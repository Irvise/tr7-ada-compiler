procedure Undeclared_Package_Type is
   package P is
      type Good is range 1 .. 10;
   end P;
   X : P.Missing_T;
begin
   null;
end Undeclared_Package_Type;
