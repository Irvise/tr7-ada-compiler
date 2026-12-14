with Ada.Text_IO; use Ada.Text_IO;
with Ada.Integer_Text_IO;
with Ada.Float_Text_IO;

procedure Text_IO_StdIn is
   N : Integer;
   X : Float;
begin
   Ada.Integer_Text_IO.Get (N);
   Ada.Float_Text_IO.Get (X);
   Put_Line (Integer'Image (N));
   Put_Line (Float'Image (X));
   Ada.Integer_Text_IO.Get (N);
   Put_Line (Integer'Image (N));
end Text_IO_StdIn;
