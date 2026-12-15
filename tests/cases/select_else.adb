with Ada.Text_IO; use Ada.Text_IO;
procedure Select_Else is
   task T is
      entry Wait;
      entry Result (R : out Boolean);
   end T;
   task body T is
      Used_Else : Boolean := False;
   begin
      select
         accept Wait;
      else
         Used_Else := True;
      end select;
      accept Wait;
      accept Result (R : out Boolean) do
         R := Used_Else;
      end Result;
   end T;
   R : Boolean := False;
begin
   delay 0.01;
   T.Wait;
   T.Result (R);
   Put_Line (Boolean'Image (R));
end Select_Else;
