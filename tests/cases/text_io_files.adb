with Ada.Text_IO; use Ada.Text_IO;

procedure Text_IO_Files is
   F : File_Type;
   S : String (1 .. 20);
   L : Natural;
begin
   Create (F, Out_File, "tr7_ada_text_io.tmp");
   Put (F, "hello");
   New_Line (F);
   Put (F, "world");
   New_Line (F);
   Close (F);

   Open (F, In_File, "tr7_ada_text_io.tmp");
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Close (F);
   Open (F, In_File, "tr7_ada_text_io.tmp");
   Delete (F);
end Text_IO_Files;
