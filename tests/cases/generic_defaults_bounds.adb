with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Defaults_Bounds is
   subtype ST is Integer range 11 .. 13;
   type Vec is array (ST range <>) of Integer;
   C : constant Vec := (7, 8, 9);

   subtype SL is String (5 .. 8);
   generic
      D : SL := "ABCD";
   procedure Show_Str;

   procedure Show_Str is
   begin
      Put_Line (Integer'Image (D'First) & "," & Integer'Image (D'Last) &
                "," & D);
   end Show_Str;

   procedure Use_Str is new Show_Str;

   generic
      X : Vec := (1, 2, 3);
   procedure Show_Vec;

   procedure Show_Vec is
   begin
      Put_Line (Integer'Image (X'First) & "," & Integer'Image (X'Last) &
                "," & Integer'Image (X (11)));
   end Show_Vec;

   procedure Use_Vec is new Show_Vec;

   subtype Row_Idx is Integer range 2 .. 3;
   subtype Col_Idx is Integer range 7 .. 9;
   type Mat is array (Row_Idx, Col_Idx) of Character;
   M : Mat := ("ABC", "DEF");
begin
   Put_Line (Integer'Image (C'First) & "," & Integer'Image (C'Last) &
             "," & Integer'Image (C (11)));
   Use_Str;
   Put_Line (M (2, 7) & M (3, 9));
   Use_Vec;
end Generic_Defaults_Bounds;
