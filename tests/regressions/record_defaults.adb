with Ada.Text_IO; use Ada.Text_IO;
procedure Recdefault is
   type R is record
      A : Integer := 5;
      B : Integer := 7;
   end record;
   V : R;
begin
   V.B := 9;
   Put_Line (Integer'Image (V.A) & "," & Integer'Image (V.B));
end Recdefault;
