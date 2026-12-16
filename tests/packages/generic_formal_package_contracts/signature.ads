generic
   type T is private;
   Identity : in T;
   with function Combine (Left, Right : T) return T;
package Signature is
   function Reduce (Value : T; Count : Integer) return T;
end Signature;
