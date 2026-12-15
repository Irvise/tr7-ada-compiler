with Ada.Text_IO; use Ada.Text_IO;

procedure Aggregate_Named_Bounds_Slide is
   type M is mod 10;
   type A is array (M range <>) of Integer;
   subtype C is A (2 .. 4);
   X : C := (1 => 1, 2 => 2, 3 => 3);
   Y : C;
begin
   Y := (0 => 10, 1 => 20, 2 => 30);
   Put_Line (Integer'Image (X (2)) & Integer'Image (X (3)) &
             Integer'Image (X (4)));
   Put_Line (Integer'Image (Y (2)) & Integer'Image (Y (3)) &
             Integer'Image (Y (4)));
   Y := (others => 7);
   Put_Line (Integer'Image (Y (3)));
end Aggregate_Named_Bounds_Slide;
