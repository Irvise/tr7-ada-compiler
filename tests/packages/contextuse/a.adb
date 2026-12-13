with B; use B;
package body A is
   function Quad (X : Integer) return Integer is
   begin
      return Double (Double (X));
   end Quad;
end A;
