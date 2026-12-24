with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;
with Ada.Float_Text_IO;

procedure Text_IO_Numeric_Bounds is
   F : File_Type;
   N : Integer;
   X : Float;
   Huge : String (1 .. 3000) := (others => '9');
begin
   Create (F, Out_File, "tr7_numeric_bounds.tmp");
   Put (F, Huge);
   New_Line (F);
   Put_Line (F, "1.0E99999");
   Put_Line (F, "123456789012345678901234567890");
   Close (F);

   Open (F, In_File, "tr7_numeric_bounds.tmp");
   Set_Input (F);
   begin
      Ada.Integer_Text_IO.Get (N);
      Put_Line ("int huge accepted");
   exception
      when others => Put_Line ("int huge rejected");
   end;
   Close (F);

   Open (F, In_File, "tr7_numeric_bounds.tmp");
   Set_Input (F);
   Skip_Line (F);
   begin
      Ada.Float_Text_IO.Get (X);
      Put_Line ("float exp accepted");
   exception
      when others => Put_Line ("float exp rejected");
   end;
   Close (F);

   Open (F, In_File, "tr7_numeric_bounds.tmp");
   Set_Input (F);
   Skip_Line (F);
   Skip_Line (F);
   begin
      Ada.Integer_Text_IO.Get (N);
      Put_Line ("int 30 accepted");
   exception
      when others => Put_Line ("int 30 rejected");
   end;
   Close (F);

   Open (F, In_File, "tr7_numeric_bounds.tmp");
   Delete (F);
end Text_IO_Numeric_Bounds;
