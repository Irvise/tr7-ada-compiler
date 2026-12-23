procedure Overload_Hides_Value_Type is
   X : Float := 1.0;
   function F (A : Integer) return Integer is
   begin
      return A;
   end F;
   function F (A : Float) return Integer is
   begin
      return Integer (A);
   end F;
   Y : Integer := X;
begin
   null;
end Overload_Hides_Value_Type;
