with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;

procedure Text_IO_Pages_Formfeed is
   F : File_Type;
   S : String (1 .. 40);
   L : Natural;
   N : Integer;
   C : Character;
begin
   Create (F, Out_File, "tr7_pages.tmp");
   Put_Line (F, "p1l1");
   Put_Line (F, "p1l2");
   New_Page (F);
   Put_Line (F, "p2l1");
   Put_Line (F, "p2l2");
   New_Page (F);
   Put_Line (F, "p3l1");
   Close (F);

   Open (F, In_File, "tr7_pages.tmp");
   Put_Line ("open eop=" & Boolean'Image (End_Of_Page (F))
             & " eol=" & Boolean'Image (End_Of_Line (F))
             & " eof=" & Boolean'Image (End_Of_File (F)));
   Skip_Page (F);
   Get_Line (F, S, L);
   Put_Line ("after skip1: " & S (1 .. L));
   Put_Line ("p2 eop=" & Boolean'Image (End_Of_Page (F)));
   Set_Line (F, 2);
   Get_Line (F, S, L);
   Put_Line ("set2: " & S (1 .. L));
   Close (F);

   Open (F, In_File, "tr7_pages.tmp");
   Skip_Page (F);
   Skip_Page (F);
   Get_Line (F, S, L);
   Put_Line ("page3: " & S (1 .. L));
   Put_Line ("end eol=" & Boolean'Image (End_Of_Line (F))
             & " eop=" & Boolean'Image (End_Of_Page (F))
             & " eof=" & Boolean'Image (End_Of_File (F)));
   Close (F);

   --  Form-feed handling around numeric and character input.
   Create (F, Out_File, "tr7_ff.tmp");
   Put (F, "9");
   Put (F, Character'Val (12));
   Put (F, "8");
   Put_Line (F, "7");
   Close (F);
   Open (F, In_File, "tr7_ff.tmp");
   Set_Input (F);
   Ada.Integer_Text_IO.Get (N, Width => 1);
   Put_Line (Integer'Image (N));
   Ada.Integer_Text_IO.Get (N);
   Put_Line (Integer'Image (N));
   Close (F);

   Create (F, Out_File, "tr7_ff2.tmp");
   Put (F, "abc");
   Put (F, Character'Val (12));
   Put_Line (F, "def");
   Close (F);
   Open (F, In_File, "tr7_ff2.tmp");
   Set_Input (F);
   Get (F, C); Put_Line (Character'Image (C));
   Get (F, C); Put_Line (Character'Image (C));
   Get (F, C); Put_Line (Character'Image (C));
   Get (F, C); Put_Line (Character'Image (C));
   Close (F);

   Open (F, In_File, "tr7_pages.tmp");
   Delete (F);
   Open (F, In_File, "tr7_ff.tmp");
   Delete (F);
   Open (F, In_File, "tr7_ff2.tmp");
   Delete (F);
end Text_IO_Pages_Formfeed;
