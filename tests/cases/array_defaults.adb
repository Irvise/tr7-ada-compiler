with Ada.Text_IO; use Ada.Text_IO;

procedure Array_Defaults is

   type Color is (Unknown, Red, Green)
      with Default_Value => Unknown;

   type Colors is array (1 .. 3) of Color
      with Default_Component_Value => Green;

   X : Colors := (others => <>);
   Y : Colors := (1 => Red, 2 | 3 => <>);

   function Make return Colors is
     (1 => Red, others => <>);

begin
   Put_Line (Color'Image (X (1)) & Color'Image (X (2)));
   Put_Line (Color'Image (Y (1)) & Color'Image (Y (2)));
   Put_Line (Boolean'Image (Make = Y));
end Array_Defaults;
