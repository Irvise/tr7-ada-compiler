package body Consumer is
   function Calc (Value : E) return E is
   begin
      return S.Reduce (Value, 3) + Identity;
   end Calc;
end Consumer;
