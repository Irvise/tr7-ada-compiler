with Ada.Text_IO; use Ada.Text_IO;

procedure Renamed_Default is
   package PK is
      type T1 is new Integer;
      C1 : constant T1 := 1;
      procedure P3 (P : T1 := C1 + 1);
      procedure P5 (P : T1 := C1 + 2) renames P3;
   end PK;

   package body PK is
      procedure P3 (P : T1 := C1 + 1) is
      begin
         Put_Line (Integer'Image (Integer (P)));
      end P3;
   end PK;
begin
   PK.P5;
end Renamed_Default;
