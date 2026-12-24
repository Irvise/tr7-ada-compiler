procedure Qualification_Float_Mismatch is
   type F1 is new Float;
   type F2 is new Float;
   function G return F2 is
   begin
      return 2.0;
   end G;
   X : F1 := F1'(G);
begin
   null;
end Qualification_Float_Mismatch;
