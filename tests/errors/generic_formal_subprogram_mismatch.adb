procedure Generic_Formal_Subprogram_Mismatch is
   function Wrong (X : Float) return Integer is
   begin
      return Integer (X);
   end Wrong;
   generic
      with function F (X : Integer) return Integer;
   package GP is
      function Run (X : Integer) return Integer;
   end GP;
   package body GP is
      function Run (X : Integer) return Integer is
      begin
         return F (X);
      end Run;
   end GP;
   package P is new GP (F => Wrong);
begin
   if P.Run (1) = 1 then
      null;
   end if;
end Generic_Formal_Subprogram_Mismatch;
