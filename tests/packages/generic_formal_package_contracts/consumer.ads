with Provider;
with Signature;
generic
   with package P is new Provider (<>);
   use P;
   with package S is new Signature
     (T => E, Identity => Identity, Combine => Add);
package Consumer is
   function Calc (Value : E) return E;
end Consumer;
