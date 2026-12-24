with Ada.Text_IO; use Ada.Text_IO;

procedure Text_IO_Flush_Streaming is
   F : File_Type;
   S : String (1 .. 100);
   L : Natural;
   Count : Natural := 0;
begin
   Create (F, Out_File, "tr7_flush_stream.tmp");
   Put (F, "abc");
   Flush (F);
   Put (F, "def");
   New_Line (F);
   Put_Line (F, "gh");
   Put (F, "part");
   Flush (F);
   Put (F, "ial");
   New_Line (F);
   Close (F);

   Open (F, In_File, "tr7_flush_stream.tmp");
   for I in 1 .. 3 loop
      Get_Line (F, S, L);
      Put_Line (S (1 .. L));
   end loop;
   Put_Line ("eof=" & Boolean'Image (End_Of_File (F)));
   Close (F);

   Open (F, Append_File, "tr7_flush_stream.tmp");
   Put (F, "x");
   Flush (F);
   Put (F, "y");
   Close (F);

   Open (F, In_File, "tr7_flush_stream.tmp");
   for I in 1 .. 4 loop
      Get_Line (F, S, L);
      Put_Line (S (1 .. L));
   end loop;
   Put_Line ("eof=" & Boolean'Image (End_Of_File (F)));
   Reset (F, In_File);
   Get_Line (F, S, L);
   Put_Line ("again=" & S (1 .. L));
   Reset (F, Out_File);
   Put_Line (F, "fresh");
   Close (F);

   Open (F, In_File, "tr7_flush_stream.tmp");
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Close (F);

   --  Moderate-size streaming smoke test: flush after every line.
   Create (F, Out_File, "tr7_flush_many.tmp");
   for I in 1 .. 2000 loop
      Put (F, "line");
      New_Line (F);
      Flush (F);
   end loop;
   Close (F);
   Open (F, In_File, "tr7_flush_many.tmp");
   while not End_Of_File (F) loop
      Get_Line (F, S, L);
      Count := Count + 1;
   end loop;
   Put_Line (Integer'Image (Count));
   Close (F);

   Open (F, In_File, "tr7_flush_stream.tmp");
   Delete (F);
   Open (F, In_File, "tr7_flush_many.tmp");
   Delete (F);
end Text_IO_Flush_Streaming;
