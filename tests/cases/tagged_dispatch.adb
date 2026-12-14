with Ada.Text_IO; use Ada.Text_IO;

procedure Tagged_Dispatch is

   type Root is tagged record
      A : Integer := 1;
   end record;

   type Child is new Root with record
      B : Integer := 2;
   end record;

   C : Child := (A => 5, B => 7);
   D : Child := Child'(Root with B => 9);

begin
   Put_Line (Integer'Image (C.A) & Integer'Image (C.B));
   Put_Line (Integer'Image (D.A) & Integer'Image (D.B));
end Tagged_Dispatch;
