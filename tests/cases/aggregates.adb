with Ada.Text_IO; use Ada.Text_IO;
procedure Aggregates is
   type Vec is array (1 .. 4) of Integer;
   V : Vec := (others => 7);
   type Rec is record A, B : Integer; end record;
   R : Rec := (others => 3);
begin
   for I in V'Range loop Put_Line (Integer'Image (V (I))); end loop;
   Put_Line (Integer'Image (R.A) & "," & Integer'Image (R.B));
end Aggregates;
