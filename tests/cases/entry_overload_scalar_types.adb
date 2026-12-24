with Ada.Text_IO; use Ada.Text_IO;
procedure Rev_Entry_Overload2 is
   type NewInt is new Integer;
   S : String (1 .. 2) := "12";
   task T is
      entry E (X : NewInt);
      entry E (X : Integer);
   end T;
   task body T is
   begin
      loop
         select
            accept E (X : NewInt) do
               S (1) := 'A';
            end E;
         or
            accept E (X : Integer) do
               S (2) := 'B';
            end E;
         or
            terminate;
         end select;
      end loop;
   end T;
begin
   T.E (NewInt'(1));
   T.E (Integer'(2));
   Put_Line (S);
end Rev_Entry_Overload2;
