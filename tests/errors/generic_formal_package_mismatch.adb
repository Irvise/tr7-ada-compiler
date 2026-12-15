procedure Generic_Formal_Package_Mismatch is
   generic
      X : Integer;
   package Base is
      function Get return Integer;
   end Base;
   package body Base is
      function Get return Integer is
      begin
         return X;
      end Get;
   end Base;
   generic
      Y : Integer;
   package Other is
      function Get return Integer;
   end Other;
   package body Other is
      function Get return Integer is
      begin
         return Y;
      end Get;
   end Other;
   generic
      with package P is new Base (<>);
   package Wrapper is
      function Value return Integer;
   end Wrapper;
   package body Wrapper is
      function Value return Integer is
      begin
         return P.Get + 1;
      end Value;
   end Wrapper;
   package O is new Other (1);
   package W is new Wrapper (P => O);
begin
   if W.Value = 2 then
      null;
   end if;
end Generic_Formal_Package_Mismatch;
