with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Entry_Argument_Checks is
   type Arr is array (1 .. 3) of Integer;
   Result : Integer := 0;

   task T is
      entry Set (V : in Integer; R : out Integer);
      entry Put (A : Arr := (1, 2, 3, 4));
   end T;

   task body T is
   begin
      loop
         select
            accept Set (V : in Integer; R : out Integer) do
               R := V + 1;
            end Set;
         or
            accept Put (A : Arr := (1, 2, 3, 4)) do
               null;
            end Put;
         or
            terminate;
         end select;
      end loop;
   end T;
begin
   T.Set (4, Result);
   Put_Line (Integer'Image (Result));
   begin
      T.Put;
      Put_Line ("NO ERROR");
   exception
      when Constraint_Error =>
         Put_Line ("CONSTRAINT_ERROR");
   end;
end Task_Entry_Argument_Checks;
