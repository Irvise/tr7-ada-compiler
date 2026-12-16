with Ada.Text_IO; use Ada.Text_IO;
with Ada.Wide_Text_IO;

procedure Wide_Text_IO_Test is
   F : Ada.Wide_Text_IO.File_Type;
   C : Wide_Character := ' ';
   S : Wide_String (1 .. 6) := (others => ' ');
   Last : Natural := 0;
begin
   Ada.Wide_Text_IO.Create (F, Ada.Wide_Text_IO.Out_File, "tr7_wide_io.tmp");
   Ada.Wide_Text_IO.Put (F, 'W');
   Ada.Wide_Text_IO.Put (F, "ide");
   Ada.Wide_Text_IO.New_Line (F);
   Ada.Wide_Text_IO.Put_Line (F, "Hello!");
   Ada.Wide_Text_IO.Close (F);

   Ada.Wide_Text_IO.Open (F, Ada.Wide_Text_IO.In_File, "tr7_wide_io.tmp");
   Ada.Wide_Text_IO.Get (F, C);
   Put_Line (Boolean'Image (C = 'W'));
   Ada.Wide_Text_IO.Skip_Line (F);
   Ada.Wide_Text_IO.Get_Line (F, S, Last);
   Put_Line (Integer'Image (Last));
   Put_Line (Boolean'Image (S = "Hello!"));
   Put_Line (Boolean'Image (Ada.Wide_Text_IO.End_Of_File (F)));
   Ada.Wide_Text_IO.Close (F);
   Ada.Wide_Text_IO.Open (F, Ada.Wide_Text_IO.In_File, "tr7_wide_io.tmp");
   Ada.Wide_Text_IO.Delete (F);
end Wide_Text_IO_Test;
