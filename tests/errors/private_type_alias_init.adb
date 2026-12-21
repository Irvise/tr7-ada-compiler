procedure Private_Type_Alias_Init is
   package P is
      type T is private;
   private
      type T is range 1 .. 10;
   end P;
   subtype S is P.T;
   D : S := 1;
begin
   null;
end Private_Type_Alias_Init;
