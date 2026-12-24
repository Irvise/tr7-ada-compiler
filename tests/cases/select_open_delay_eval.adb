with Ada.Text_IO; use Ada.Text_IO;

procedure Select_Open_Delay_Eval is
   Evaluated : Boolean := False;

   function Delay_Value return Duration is
   begin
      Evaluated := True;
      return 10.0;
   end Delay_Value;

   task T is
      entry E;
   end T;

   task body T is
   begin
      select
         accept E;
      or
         delay Delay_Value;
      end select;
   end T;
begin
   T.E;
   Put_Line (Boolean'Image (Evaluated));
end Select_Open_Delay_Eval;
