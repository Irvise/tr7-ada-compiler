with Ada.Text_IO; use Ada.Text_IO;

procedure Text_IO_Files_More is
   F : File_Type;
   S : String (1 .. 20);
   L : Natural;
begin
   Create (F, Out_File, "tr7_more_io.tmp");
   Put_Line (F, "one");
   Put (F, 'x');
   Put_Line (F, "y");
   New_Line (F, 2);
   Put_Line (F, "last");
   Close (F);

   Open (F, In_File, "tr7_more_io.tmp");
   Skip_Line (F);
   Get_Line (F, S, L);
   Put_Line ("[" & S (1 .. L) & "]");
   Skip_Line (F);
   Get_Line (F, S, L);
   Put_Line ("[" & S (1 .. L) & "]");
   Get_Line (F, S, L);
   Put_Line ("[" & S (1 .. L) & "]");
   Close (F);

   Create (F, Out_File, "tr7_append_io.tmp");
   Put_Line (F, "a");
   Close (F);
   Open (F, Append_File, "tr7_append_io.tmp");
   Put_Line (F, "b");
   Close (F);

   Open (F, In_File, "tr7_append_io.tmp");
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Close (F);

   Open (F, In_File, "tr7_more_io.tmp");
   Delete (F);
   Open (F, In_File, "tr7_append_io.tmp");
   Delete (F);
end Text_IO_Files_More;
