procedure Generic_Invalid_String_Actual is
   generic
      type T is private;
      with function Foo (X : T) return T is <>;
   package Inner is
      function Call (X : T) return T;
   end Inner;
   package Body_Inner is new Inner (T => Integer, Foo => "hello");
begin
   null;
end Generic_Invalid_String_Actual;
