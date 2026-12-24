with Ada.Text_IO; use Ada.Text_IO;

procedure Text_IO_Append_Reset is
   F : File_Type;
   S : String (1 .. 80);
   L : Natural;
begin
   Create (F, Out_File, "tr7_append_reset.tmp");
   Put_Line (F, "first");
   Flush (F);
   Put_Line (F, "second");
   Close (F);

   Open (F, Append_File, "tr7_append_reset.tmp");
   Put_Line (F, "third");
   Flush (F);
   Put_Line (F, "fourth");
   Close (F);

   Open (F, In_File, "tr7_append_reset.tmp");
   for I in 1 .. 4 loop
      Get_Line (F, S, L);
      Put_Line (S (1 .. L));
   end loop;
   if End_Of_File (F) then
      Put_Line ("EOF");
   end if;
   Reset (F, In_File);
   Get_Line (F, S, L);
   Put_Line ("again:" & S (1 .. L));

   Reset (F, Out_File);
   Put_Line (F, "fresh");
   Close (F);
   Open (F, In_File, "tr7_append_reset.tmp");
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));

   Close (F);
   Open (F, In_File, "tr7_append_reset.tmp");
   Delete (F);
end Text_IO_Append_Reset;
