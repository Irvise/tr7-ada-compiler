with Ada.Text_IO; use Ada.Text_IO;

procedure Select_Goto_Flow is
   Flow : String (1 .. 2) := "XX";
   Index : Integer := 1;
begin
   declare
      task T is
         entry E1;
         entry E2;
      end T;
      task body T is
      begin
         while E2'Count <= 0 loop
            delay 0.01;
         end loop;
         select
            accept E1 do
               Put_Line ("bad-e1");
            end E1;
         or
            accept E2;
            goto L1;
            Put_Line ("bad-goto");
         or
            delay 1.0;
            Put_Line ("bad-delay");
         end select;
         Put_Line ("bad-destination");
         <<L1>>
         Flow (Index) := 'A';
         Index := Index + 1;
      end T;
   begin
      T.E2;
   end;

   declare
      task T is
         entry E1;
         entry E2;
      end T;
      task body T is
      begin
         select
            accept E1 do
               Put_Line ("bad-e1b");
            end E1;
         or
            accept E2 do
               Put_Line ("bad-e2b");
            end E2;
         or
            delay 0.01;
            goto L2;
            Put_Line ("bad-goto2");
         end select;
         Put_Line ("bad-destination2");
         <<L2>>
         Flow (Index) := 'B';
         Index := Index + 1;
      end T;
   begin
      null;
   end;

   Put_Line (Flow);
end Select_Goto_Flow;
