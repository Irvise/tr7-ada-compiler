with Ada.Text_IO;
procedure Alias is
   type Vec is array (1 .. 3) of Integer;
   V : Vec := (1, 2, 3);
   procedure Inc (X : in out Integer) is
   begin
      X := X + 10;
   end Inc;
begin
   Inc (V (2));
   for I in V'Range loop
      Ada.Text_IO.Put_Line (Integer'Image (V (I)));
   end loop;
end Alias;
