with Ada.Text_IO; use Ada.Text_IO;
procedure Membership is
   type E is (A, B, C);
   X : Integer := 2;
   Y : E := B;
begin
   Put_Line (Boolean'Image (X in 1 .. 3));
   Put_Line (Boolean'Image (X not in 1 .. 3));
   Put_Line (Boolean'Image (Y in E));
   Put_Line (Boolean'Image (A in E));
end Membership;
