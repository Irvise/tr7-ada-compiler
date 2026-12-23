with Direct_IO;
procedure Element_IO_Set_Index_Zero is
   package DIO is new Direct_IO (Integer);
   F : DIO.File_Type;
begin
   DIO.Create (F, DIO.Inout_File, "set_index_zero.dat");
   DIO.Set_Index (F, 0);
end Element_IO_Set_Index_Zero;
