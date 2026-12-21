procedure Use_Type_Package is
   package P is
      type T is range 1 .. 10;
   end P;
   use type P;
begin
   null;
end Use_Type_Package;
