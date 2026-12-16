generic
   type E is range <>;
package Provider is
   Identity : constant E := 1;
   function Add (Left, Right : E) return E;
end Provider;
