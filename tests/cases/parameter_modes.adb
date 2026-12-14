with Ada.Text_IO; use Ada.Text_IO;
procedure Parameter_Modes is
   procedure Update (In_V : in Integer; Out_V : out Integer; IO_V : in out Integer) is
   begin
      Out_V := In_V + IO_V;
      IO_V := IO_V + 10;
   end Update;
   A : Integer := 1;
   B : Integer := 2;
   C : Integer := 3;
begin
   Update (A, B, C);
   Put_Line (Integer'Image (A));
   Put_Line (Integer'Image (B));
   Put_Line (Integer'Image (C));
end Parameter_Modes;
