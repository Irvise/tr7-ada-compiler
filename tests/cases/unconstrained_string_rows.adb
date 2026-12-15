with Ada.Text_IO; use Ada.Text_IO;

procedure Unconstrained_String_Rows is
   subtype SM is Integer range 1 .. 10;
   type Mat is array (SM range <>, SM range <>) of Character;

   function Make return Mat is
   begin
      return (1 => "WHEN", 2 => "WHAT");
   end Make;
begin
   Put_Line (Make (1, 1) & Make (2, 4));
   Put_Line (Integer'Image (Character'Pos (Make (1, 1))));
end Unconstrained_String_Rows;
