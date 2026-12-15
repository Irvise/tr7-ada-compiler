with Ada.Text_IO; use Ada.Text_IO;
procedure File_Mode_Errors is
   F : File_Type;
   S : String (1 .. 10);
   L : Natural;
begin
   Create (F, Out_File, "tr7_mode_errors.tmp");
   Put_Line (F, "abc");
   Close (F);
   Open (F, Append_File, "tr7_mode_errors.tmp");
   Put_Line (F, "def");
   begin
      Get_Line (F, S, L);
      Put_Line ("getline-missing");
   exception
      when Mode_Error => Put_Line ("getline-mode");
   end;
   begin
      if End_Of_File (F) then
         Put_Line ("eof-true");
      else
         Put_Line ("eof-false");
      end if;
   exception
      when Mode_Error => Put_Line ("eof-mode");
   end;
   Close (F);
   Open (F, In_File, "tr7_mode_errors.tmp");
   begin
      Put (F, "x");
      Put_Line ("put-missing");
   exception
      when Mode_Error => Put_Line ("put-mode");
   end;
   Close (F);
end File_Mode_Errors;
