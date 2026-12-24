package body P is
   task body T is
   begin
      accept A;
   end T;

   procedure Q is
      task type T is
         entry B;
      end T;
      task body T is
      begin
         accept B;
      end T;
   begin
      null;
   end Q;
end P;
