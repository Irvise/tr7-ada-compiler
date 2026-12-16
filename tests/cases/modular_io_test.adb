with Ada.Text_IO; use Ada.Text_IO;

procedure Modular_IO_Test is
   type Mod_Type is mod 2**16;
   package Mod_IO is new Ada.Text_IO.Modular_IO (Mod_Type);
   use type Mod_Type;

   X : Mod_Type := 0;
   Last : Positive;
   S : String (1 .. 10) := (others => ' ');
   F : Ada.Text_IO.File_Type;
begin
   Mod_IO.Put (To => S, Item => 97, Base => 2);
   Put_Line (S);
   Mod_IO.Get (From => S, Item => X, Last => Last);
   Put_Line (Boolean'Image (X = 97));

   Mod_IO.Put (To => S, Item => 255, Base => 16);
   Put_Line (S);
   Mod_IO.Get (From => S, Item => X, Last => Last);
   Put_Line (Boolean'Image (X = 255));

   Create (F, Out_File, "tr7_modular_io.tmp");
   Mod_IO.Put (File => F, Item => 1025, Width => 6, Base => 10);
   Put (F, "-10");
   Close (F);

   Open (F, In_File, "tr7_modular_io.tmp");
   Mod_IO.Get (F, X, Width => 6);
   Put_Line (Boolean'Image (X = 1025));
   begin
      Mod_IO.Get (F, X, Mod_IO.Default_Width);
      Put_Line ("missing-data-error");
   exception
      when Data_Error =>
         Put_Line ("data-error");
   end;
   Close (F);
   Open (F, In_File, "tr7_modular_io.tmp");
   Delete (F);
end Modular_IO_Test;
