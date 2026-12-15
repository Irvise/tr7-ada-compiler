with Ada.Text_IO; use Ada.Text_IO;

procedure Null_Access_Indexing is
   type Vec is array (Integer range <>) of Integer;
   subtype Fixed is Vec (1 .. 3);
   type Acc is access Fixed;

   B : Acc := null;
   S : Vec (2 .. 3);

   function F return Acc is
   begin
      return null;
   end F;
begin
   begin
      Put_Line (Integer'Image (B (1)));
   exception
      when Constraint_Error =>
         Put_Line ("index-ce");
   end;

   begin
      Put_Line (Integer'Image (F (2)));
   exception
      when Constraint_Error =>
         Put_Line ("func-index-ce");
   end;

   begin
      S := B (2 .. 3);
      Put_Line ("slice-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("slice-ce");
   end;
end Null_Access_Indexing;
