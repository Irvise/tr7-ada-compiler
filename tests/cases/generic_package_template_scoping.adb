with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Package_Template_Scoping is
   generic
      type T is private;
   package P is
      X : Integer := 1;
   end P;

   package P1 is new P (Integer);
   package P3 is new P (Integer);
begin
   Put_Line (Integer'Image (P1.X));
   declare
      generic
         type T is private;
      package P is
         Y : Boolean := True;
      end P;
      package P2 is new P (Integer);
   begin
      Put_Line (Boolean'Image (P2.Y));
   end;
   Put_Line (Integer'Image (P3.X));
end Generic_Package_Template_Scoping;
