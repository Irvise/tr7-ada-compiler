with Ada.Text_IO; use Ada.Text_IO;
with System;

procedure Representation_Pack is
   type Small is range 0 .. 63;
   for Small'Size use 6;

   type Small_Array is array (1 .. 8) of Small;
   pragma Pack (Small_Array);

   type Word_Array is array (1 .. System.Word_Size) of Boolean;
   pragma Pack (Word_Array);

   type Bytes is range 0 .. 255;
   for Bytes'Size use 8;

   type Aligned is range 0 .. 15;
   for Aligned'Size use 16;
   for Aligned'Alignment use 16;

   A : Word_Array := (others => False);
   B : Small_Array := (others => 0);
   X : Small := 0;
   Y : Bytes := 0;
   Z : Aligned := 0;

   type Ptr is access all Integer;
   for Ptr'Storage_Size use 0;

   type Status is (Ok, Bad);
   for Status use (Ok => 1, Bad => 5);

   type Rec is record
      F1 : Boolean;
      F2 : Boolean;
   end record;
   for Rec use record
      F1 at 0 range 0 .. 0;
      F2 at 0 range 1 .. 1;
   end record;
   R : Rec := (False, True);
begin
   Put_Line (Integer'Image (Word_Array'Size));
   Put_Line (Integer'Image (Word_Array'Component_Size));
   Put_Line (Integer'Image (A'Size));
   Put_Line (Integer'Image (Small'Size));
   Put_Line (Integer'Image (B'Size));
   Put_Line (Integer'Image (X'Size));
   Put_Line (Integer'Image (Bytes'Size));
   Put_Line (Integer'Image (Y'Size));
   Put_Line (Integer'Image (Aligned'Size));
   Put_Line (Integer'Image (Aligned'Alignment));
   Put_Line (Integer'Image (Z'Size));
   Put_Line (Integer'Image (Ptr'Storage_Size));
   Put_Line (Boolean'Image (Status'Pos (Bad) = 1));
   Put_Line (Boolean'Image (R.F2));
end Representation_Pack;
