procedure Assign_Generic_In_Object is
   generic
      X : in Integer;
   package GP is
      procedure Clobber;
   end GP;
   package body GP is
      procedure Clobber is
      begin
         X := 2;
      end Clobber;
   end GP;
   package P is new GP (1);
begin
   P.Clobber;
end Assign_Generic_In_Object;
