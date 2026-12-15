with Ada.Text_IO; use Ada.Text_IO;
procedure Enum_Shadow is
   type E is (Red, Blue);
   procedure Inner is
      Red : E := Blue;
      Y : E := Red;
   begin
      Put_Line (E'Image (Y));
   end Inner;
begin
   Inner;
end Enum_Shadow;
