procedure Use_Type_Not_Type is
   package P is
      X : Integer := 1;
   end P;
   use type P.X;
begin
   null;
end Use_Type_Not_Type;
