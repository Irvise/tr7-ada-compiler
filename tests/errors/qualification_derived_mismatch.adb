procedure Qualification_Derived_Mismatch is
   type Base is new Integer;
   type Derived is new Base;
   function G return Base is
   begin
      return 1;
   end G;
   X : Derived := Derived'(G);
begin
   null;
end Qualification_Derived_Mismatch;
