with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Formal_Defaults is
   generic
      type T is private;
      C : T;
      with procedure Show (X : T := C);
   procedure Use_Show;

   procedure Use_Show is
   begin
      Show;
   end Use_Show;

   procedure Actual_Show (X : Integer := 99) is
   begin
      Put_Line (Integer'Image (X));
   end Actual_Show;

   procedure Run is new Use_Show (Integer, 5, Actual_Show);
begin
   Run;
end Generic_Formal_Defaults;
