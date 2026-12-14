with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;
with Ada.Float_Text_IO;

procedure Text_IO_Numeric_Get is
   F : File_Type;
   N : Integer;
   X : Float;
begin
   Create (F, Out_File, "tr7_numeric.tmp");
   Put_Line (F, "123 4.5");
   Put_Line (F, "77");
   Close (F);

   Open (F, In_File, "tr7_numeric.tmp");
   Set_Input (F);
   Ada.Integer_Text_IO.Get (N);
   Ada.Float_Text_IO.Get (X);
   Put_Line (Integer'Image (N));
   Put_Line (Float'Image (X));
   Ada.Integer_Text_IO.Get (N);
   Put_Line (Integer'Image (N));
   Close (F);
   Open (F, In_File, "tr7_numeric.tmp");
   Delete (F);
end Text_IO_Numeric_Get;
