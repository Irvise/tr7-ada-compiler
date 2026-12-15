with Ada.Text_IO; use Ada.Text_IO;

procedure Extension_Aggregate_Positional is
   type Parent is tagged record
      A : Integer;
   end record;
   type Child is new Parent with record
      B : String (1 .. 3);
   end record;
   type Grand is new Child with record
      C : Integer;
   end record;

   P : Parent := (A => 1);
   Ch : Child := (P with "abc");
   G : Grand := (Ch with 9);
begin
   Put_Line (Integer'Image (Ch.A) & ":" & Ch.B);
   Put_Line (Integer'Image (G.A) & ":" & G.B & ":" & Integer'Image (G.C));
end Extension_Aggregate_Positional;
