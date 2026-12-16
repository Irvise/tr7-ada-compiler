with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Conversion;

procedure Record_Array_Bit_Layout is
   type Signed_Byte is range -128 .. 127;
   for Signed_Byte'Size use 8;

   type Byte_Enum is (Low, Mid, High);
   for Byte_Enum'Size use 8;
   for Byte_Enum use (Low => 1, Mid => 4, High => 9);

   type Rec is record
      First  : Signed_Byte;
      Flag   : Boolean;
      Choice : Byte_Enum;
   end record;
   for Rec use record
      First  at 0 range 0 .. 7;
      Flag   at 1 range 0 .. 0;
      Choice at 1 range 1 .. 8;
   end record;
   for Rec'Size use 24;

   type Bits24 is mod 2**24;
   for Bits24'Size use 24;

   function Rec_To_Bits is new Ada.Unchecked_Conversion (Rec, Bits24);
   function Bits_To_Rec is new Ada.Unchecked_Conversion (Bits24, Rec);

   R : Rec := (First => -5, Flag => True, Choice => High);
   B : Bits24;
   RR : Rec;

   type Nibble is mod 2**4;
   type Nibble_Array is array (0 .. 3) of Nibble;
   pragma Pack (Nibble_Array);
   for Nibble_Array'Size use 16;

   type Bits16 is mod 2**16;
   for Bits16'Size use 16;

   function Nibbles_To_Bits is new Ada.Unchecked_Conversion (Nibble_Array, Bits16);
   function Bits_To_Nibbles is new Ada.Unchecked_Conversion (Bits16, Nibble_Array);

   N : Nibble_Array := (16#A#, 16#5#, 16#F#, 16#3#);
   NB : Bits16;
   NN : Nibble_Array;

   type Inner is record
      Value : Nibble;
      Other : Nibble;
   end record;
   for Inner use record
      Value at 0 range 0 .. 3;
      Other at 0 range 4 .. 7;
   end record;
   for Inner'Size use 8;

   type Outer is record
      In_Rec : Inner;
      Mark   : Character;
   end record;
   for Outer use record
      In_Rec at 0 range 0 .. 7;
      Mark   at 1 range 0 .. 7;
   end record;
   for Outer'Size use 16;

   type Bits8 is mod 2**8;
   for Bits8'Size use 8;

   function Outer_To_Bits is new Ada.Unchecked_Conversion (Outer, Bits16);
   function Bits_To_Outer is new Ada.Unchecked_Conversion (Bits16, Outer);

   O : Outer := (In_Rec => (Value => 16#C#, Other => 16#3#),
                 Mark => Character'Val (65));
   OB : Bits16;
   OO : Outer;

   type Default_Rec is record
      X : Character;
      Y : Natural;
   end record;
   D : Default_Rec;
begin
   Put_Line ("REC_BITS=" & Bits24'Image (Rec_To_Bits (R)));
   B := 16#12FB#;
   RR := Bits_To_Rec (B);
   Put_Line ("REC_FIELDS=" & Integer'Image (Integer (RR.First))
             & " " & Boolean'Image (RR.Flag)
             & " " & Integer'Image (Byte_Enum'Pos (RR.Choice)));

   Put_Line ("NIBBLE_BITS=" & Bits16'Image (Nibbles_To_Bits (N)));
   NB := 16#3F5A#;
   NN := Bits_To_Nibbles (NB);
   Put_Line ("NIBBLES=" & Nibble'Image (NN (0)) & " "
             & Nibble'Image (NN (1)) & " "
             & Nibble'Image (NN (2)) & " "
             & Nibble'Image (NN (3)));

   Put_Line ("OUTER_BITS=" & Bits16'Image (Outer_To_Bits (O)));
   OB := 16#41A7#;
   OO := Bits_To_Outer (OB);
   Put_Line ("OUTER_FIELDS=" & Nibble'Image (OO.In_Rec.Value) & " "
             & Nibble'Image (OO.In_Rec.Other) & " "
             & Integer'Image (Character'Pos (OO.Mark)));

   Put_Line ("DEFAULT_LAYOUT="
             & Integer'Image (D.X'Position) & " "
             & Integer'Image (D.X'First_Bit) & " "
             & Integer'Image (D.X'Last_Bit) & " "
             & Integer'Image (D.Y'Position) & " "
             & Integer'Image (D.Y'First_Bit) & " "
             & Integer'Image (D.Y'Last_Bit) & " "
             & Integer'Image (Default_Rec'Size));
end Record_Array_Bit_Layout;
