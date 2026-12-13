with Ada.Text_IO; use Ada.Text_IO;
procedure Enumconv is
   type Parent is (E1, E2, E3, 'A', E4, E5, E6);
   subtype Sub is Parent range Parent'Val (Parent'Pos (E2)) .. Parent'Val (Parent'Pos (E5));
   type T is new Sub range Parent'Val (Parent'Pos (E3)) .. Parent'Val (Parent'Pos (E4));
   X : T := E4;
begin
   Put_Line (Parent'Image (Parent (X)));
   Put_Line (Parent'Image (E4));
   Put_Line (Integer'Image (Parent'Pos (Parent (X))) & "," & Integer'Image (Parent'Pos (E4)));
   Put_Line (Boolean'Image (Parent (X) = E4));
   Put_Line (Boolean'Image (Parent (T'Val (0)) = E1));
end Enumconv;
