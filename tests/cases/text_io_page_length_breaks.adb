with Ada.Text_IO; use Ada.Text_IO;
procedure Text_IO_Page_Length_Breaks is
   F : File_Type;
   I1 : String(1..10);
   I2 : String(1..2);
begin
   Create(F, Out_File, "tr7_page_break.tmp");
   Set_Line_Length(F, 10);
   Set_Page_Length(F, 2);
   for I in 1 .. 30 loop
      Put(F, 'C');
   end loop;
   Put_Line("pos page=" & Count'Image(Page(F)) & " line=" & Count'Image(Line(F)));
   Set_Line_Length(F, 2);
   Set_Page_Length(F, 3);
   Put(F, "DDDDDDD");
   Close(F);
   Open(F, In_File, "tr7_page_break.tmp");
   Get(F, I1);
   Put_Line("1 got=" & I1 & " eol=" & Boolean'Image(End_Of_Line(F)) & " eop=" & Boolean'Image(End_Of_Page(F)) & " eof=" & Boolean'Image(End_Of_File(F)));
   Get(F, I1);
   Put_Line("2 got=" & I1 & " eol=" & Boolean'Image(End_Of_Line(F)) & " eop=" & Boolean'Image(End_Of_Page(F)) & " eof=" & Boolean'Image(End_Of_File(F)));
   Get(F, I1);
   Get(F, I2);
   Put_Line("3 got1=" & I1 & " got2=" & I2 & " eol=" & Boolean'Image(End_Of_Line(F)) & " eop=" & Boolean'Image(End_Of_Page(F)));
   Get(F, I2);
   Put_Line("4 got2=" & I2 & " eol=" & Boolean'Image(End_Of_Line(F)) & " eop=" & Boolean'Image(End_Of_Page(F)));
   Close(F);
end Text_IO_Page_Length_Breaks;
