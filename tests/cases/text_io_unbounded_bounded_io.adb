with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO.Unbounded_IO; use Ada.Text_IO.Unbounded_IO;
with Ada.Strings.Bounded;
with Ada.Text_IO.Bounded_IO;

procedure Text_IO_Unbounded_Bounded_IO is
   package B_Str is new Ada.Strings.Bounded.Generic_Bounded_Length (4);
   package B_IO is new Ada.Text_IO.Bounded_IO (B_Str);
   use B_Str;
   use B_IO;

   U : Unbounded_String := To_Unbounded_String ("junk");
   US : Unbounded_String := To_Unbounded_String ("ABC");
   B : Bounded_String := To_Bounded_String ("junk");
   F : File_Type;
begin
   Create (F, Out_File, "io_ub.txt");
   Put (F, To_Unbounded_String ("Hello"));
   Put_Line (F, To_Unbounded_String (" world"));
   Put_Line (F, US);
   Close (F);

   Open (F, In_File, "io_ub.txt");
   U := Get_Line (F);
   Put_Line ("u1:" & To_String (U));
   Get_Line (F, U);
   Put_Line ("u2:" & To_String (U));
   Delete (F);

   Create (F, Out_File, "io_bd.txt");
   Put_Line (F, To_Bounded_String ("ABCD"));
   Put (F, To_Bounded_String ("Sh"));
   Put_Line (F, To_Bounded_String (""));
   Ada.Text_IO.Put_Line (F, "Too Long");
   Close (F);

   Open (F, In_File, "io_bd.txt");
   B := Get_Line (F);
   Put_Line ("b1:" & To_String (B));
   Get_Line (F, B);
   Put_Line ("b2:" & To_String (B));
   begin
      B := Get_Line (F);
      Put_Line ("unexpected");
   exception
      when Ada.Strings.Length_Error => Put_Line ("length-error");
   end;
   Delete (F);

   Create (F, Out_File, "io_named.txt");
   Put_Line (File => F, Item => To_Bounded_String ("Name"));
   Close (F);
   Open (F, In_File, "io_named.txt");
   B := Get_Line (File => F);
   Put_Line ("b4:" & To_String (B));
   Delete (F);

   Put_Line (To_String (To_Unbounded_String ("direct")));
   Put_Line (To_String (To_Bounded_String ("Bnd")));
end Text_IO_Unbounded_Bounded_IO;
