with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;
with Ada.Float_Text_IO;

procedure Text_IO_Streams is
   type Color is (Red, Green, Blue);
   package Color_IO is new Ada.Text_IO.Enumeration_IO (Color);
   F : File_Type;
   S : String (1 .. 40);
   L : Natural;
begin
   Put_Line (Standard_Output, "standard output");
   Create (F, Out_File, "tr7_streams.tmp");
   Set_Output (F);
   Put_Line ("file line");
   Ada.Integer_Text_IO.Put (42);
   New_Line;
   Ada.Float_Text_IO.Put (1.5);
   New_Line;
   Color_IO.Put (Green);
   New_Line;
   Set_Output (Standard_Output);
   Put_Line ("back to standard");
   Close (F);

   Open (F, In_File, "tr7_streams.tmp");
   while not End_Of_File (F) loop
      Get_Line (F, S, L);
      Put_Line ("[" & S (1 .. L) & "]");
   end loop;
   Close (F);
   Open (F, In_File, "tr7_streams.tmp");
   Delete (F);
end Text_IO_Streams;
