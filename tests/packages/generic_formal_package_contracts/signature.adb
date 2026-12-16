package body Signature is
   function Reduce (Value : T; Count : Integer) return T is
      Result : T := Identity;
   begin
      for I in 1 .. Count loop
         Result := Combine (Result, Value);
      end loop;
      return Result;
   end Reduce;
end Signature;
