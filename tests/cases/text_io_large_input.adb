with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;

procedure Text_IO_Large_Input is
   F : File_Type;
   S : String (1 .. 100);
   L : Natural;
   Count : Natural := 0;
begin
   Create (F, Out_File, "tr7_large_input.tmp");
   for I in 1 .. 2500 loop
      Ada.Integer_Text_IO.Put (F, I, 1);
      New_Line (F);
   end loop;
   Close (F);

   Open (F, In_File, "tr7_large_input.tmp");
   Put_Line (Boolean'Image (End_Of_File (F)));
   Put_Line (Boolean'Image (End_Of_Line (F)));
   Skip_Line (F);
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Skip_Line (F, 98);
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   Set_Line (F, 1500);
   Get_Line (F, S, L);
   Put_Line (S (1 .. L));
   while not End_Of_File (F) loop
      if not End_Of_Line (F) then
         Get_Line (F, S, L);
         Count := Count + 1;
      else
         Get_Line (F, S, L);
      end if;
   end loop;
   Put_Line (Integer'Image (Count));
   Close (F);

   Open (F, In_File, "tr7_large_input.tmp");
   Delete (F);
end Text_IO_Large_Input;
