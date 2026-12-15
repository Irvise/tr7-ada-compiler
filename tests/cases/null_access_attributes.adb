with Ada.Text_IO; use Ada.Text_IO;

procedure Null_Access_Attributes is
   task type TT is
      entry E;
   end TT;

   task body TT is
   begin
      accept E;
   end TT;

   type Acc_TT is access TT;
   type Arr is array (Integer range <>) of Integer;
   type Acc_Arr is access Arr;

   P : Acc_TT := null;
   Q : Acc_Arr := null;
begin
   begin
      if P'Callable then
         Put_Line ("callable-true");
      else
         Put_Line ("callable-false");
      end if;
   exception
      when Constraint_Error =>
         Put_Line ("callable-ce");
   end;

   begin
      if P'Terminated then
         Put_Line ("terminated-true");
      else
         Put_Line ("terminated-false");
      end if;
   exception
      when Constraint_Error =>
         Put_Line ("terminated-ce");
   end;

   begin
      Put_Line (Integer'Image (Q'First));
   exception
      when Constraint_Error =>
         Put_Line ("first-ce");
   end;

   begin
      Put_Line (Integer'Image (Q'Length));
   exception
      when Constraint_Error =>
         Put_Line ("length-ce");
   end;
end Null_Access_Attributes;
