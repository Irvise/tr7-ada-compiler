procedure Qualification_Lvalue_Mismatch is
   type Base is new Integer;
   type Derived is new Base;
   B : Base := 1;
   D : Derived := 1;
begin
   D := Derived'(B);
end Qualification_Lvalue_Mismatch;
