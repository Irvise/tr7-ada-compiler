with Ada.Text_IO; use Ada.Text_IO;
procedure Aggarg is
   type R is record X, Y : Integer; end record;
   procedure Show (V : R) is
   begin
      Put_Line (Integer'Image (V.X) & "," & Integer'Image (V.Y));
   end Show;
begin
   Show ((X => 1, Y => 2));
end Aggarg;
