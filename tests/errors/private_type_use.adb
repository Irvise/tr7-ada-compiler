procedure Private_Type_Use is
   package P is
      type T is private;
   private
      type T is range 1 .. 10;
   end P;
   X : P.T := 1;
begin
   null;
end Private_Type_Use;
