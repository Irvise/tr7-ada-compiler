with Ada.Text_IO; use Ada.Text_IO;
with Ada.Environment_Variables; use Ada.Environment_Variables;

procedure Environment_Variables_Test is
   Seen : Natural := 0;

   procedure Visit (Name, Value : in String) is
   begin
      if Name = "TR7_ADA_TEST_VAR" and Value = "Madison" then
         Seen := Seen + 1;
      end if;
   end Visit;
begin
   if Exists ("TR7_ADA_TEST_VAR") then
      Clear ("TR7_ADA_TEST_VAR");
   end if;

   Put_Line (Boolean'Image (Exists ("TR7_ADA_TEST_VAR")));
   Put_Line (Value ("TR7_ADA_TEST_VAR", "Maui"));

   Set ("TR7_ADA_TEST_VAR", "San Diego");
   Put_Line (Boolean'Image (Exists ("TR7_ADA_TEST_VAR")));
   Put_Line (Value ("TR7_ADA_TEST_VAR", "Maui"));

   Set ("TR7_ADA_TEST_VAR", "Madison");
   Iterate (Visit'Access);
   Put_Line (Natural'Image (Seen));

   begin
      Put_Line (Value ("TR7_ADA_TEST_VAR"));
      Put_Line ("missing-variable");
   exception
      when Constraint_Error =>
         Put_Line ("constraint-error");
   end;

   Clear ("TR7_ADA_TEST_VAR");
   Put_Line (Boolean'Image (Exists ("TR7_ADA_TEST_VAR")));
   Put_Line (Value ("TR7_ADA_TEST_VAR", "Nassau"));
end Environment_Variables_Test;
