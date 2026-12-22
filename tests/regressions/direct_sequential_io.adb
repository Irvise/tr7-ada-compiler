with Direct_IO;
with Sequential_IO;
with Ada.Text_IO; use Ada.Text_IO;
procedure Direct_Sequential_IO is
   package DIO is new Direct_IO (Integer);
   package SIO is new Sequential_IO (Integer);
   DF : DIO.File_Type;
   SF : SIO.File_Type;
   V : Integer;
begin
   DIO.Create (DF, DIO.Inout_File, "direct_io_test.dat");
   DIO.Write (DF, 10);
   DIO.Write (DF, 20);
   DIO.Write (DF, 30);
   Put_Line (Integer'Image (Integer (DIO.Size (DF))));
   DIO.Set_Index (DF, 2);
   DIO.Read (DF, V);
   Put_Line (Integer'Image (V));
   DIO.Read (DF, V);
   Put_Line (Integer'Image (V));
   DIO.Delete (DF);

   SIO.Create (SF, SIO.Out_File, "sequential_io_test.dat");
   SIO.Write (SF, 1);
   SIO.Write (SF, 2);
   SIO.Write (SF, 3);
   SIO.Close (SF);
   SIO.Open (SF, SIO.In_File, "sequential_io_test.dat");
   while not SIO.End_Of_File (SF) loop
      SIO.Read (SF, V);
      Put_Line (Integer'Image (V));
   end loop;
   SIO.Delete (SF);
end Direct_Sequential_IO;
