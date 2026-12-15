with Ada.Text_IO; use Ada.Text_IO;
with Ada.Command_Line;

procedure Command_Line is
begin
   Put_Line (Natural'Image (Ada.Command_Line.Argument_Count));

   begin
      Put_Line (Ada.Command_Line.Argument (1));
      Put_Line ("bad-argument");
   exception
      when Constraint_Error =>
         Put_Line ("argument-ce");
   end;

   Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Success);
   Put_Line ("done");
end Command_Line;
