with Ada.Text_IO; use Ada.Text_IO;
procedure Text_IO_Closed_Mode is
   F : File_Type;
begin
   Put_Line (File_Mode'Image (Mode (F)));
end Text_IO_Closed_Mode;
