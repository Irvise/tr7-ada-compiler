with Ada.Text_IO; use Ada.Text_IO;
with Ada.Text_IO.Complex_IO;
with Ada.Numerics.Generic_Complex_Types;

procedure Complex_IO_Test is
   type Real_Type is new Float;
   package CP is new Ada.Numerics.Generic_Complex_Types (Real_Type);
   package CIO is new Ada.Text_IO.Complex_IO (CP);
   use type CP.Complex;

   X : CP.Complex := (3.0, 9.0);
   S : String (1 .. 15) := (others => ' ');
   Short : String (1 .. 2);
   Last : Positive;
begin
   CIO.Put (To => S, Item => X, Aft => 1, Exp => 0);
   Put_Line (S);

   CIO.Get (From => "(4.0, 7.0)", Item => X, Last => Last);
   Put_Line (Boolean'Image (CP.Re (X) = 4.0 and CP.Im (X) = 7.0));
   Put_Line (Integer'Image (Integer (Last)));

   begin
      CIO.Put (To => Short, Item => X, Aft => 1, Exp => 0);
      Put_Line ("bad-layout");
   exception
      when Layout_Error =>
         Put_Line ("layout-error");
   end;
end Complex_IO_Test;
