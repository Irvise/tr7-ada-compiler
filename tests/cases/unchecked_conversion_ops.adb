with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Conversion;

procedure Unchecked_Conversion_Ops is
   type Eight_Bits is mod 2**8;
   for Eight_Bits'Size use 8;

   type User_Enums is (One, Two, Four, Eight,
                       Sixteen, Thirty_Two, Sixty_Four, One_Twenty_Eight);
   for User_Enums'Size use 8;
   for User_Enums use
     (One => 1, Two => 2, Four => 4, Eight => 8,
      Sixteen => 16, Thirty_Two => 32, Sixty_Four => 64,
      One_Twenty_Eight => 128);

   function EB_2_UE is new Ada.Unchecked_Conversion (Eight_Bits, User_Enums);
   function UE_2_EB is new Ada.Unchecked_Conversion (User_Enums, Eight_Bits);

   type Signed_16 is range -2**15 + 1 .. 2**15 - 1;
   type Bits_16 is array (0 .. 1) of Character;
   pragma Pack (Bits_16);

   function S16_2_B16 is new Ada.Unchecked_Conversion (Signed_16, Bits_16);
   function B16_2_S16 is new Ada.Unchecked_Conversion (Bits_16, Signed_16);

   B : Bits_16;
   S : Signed_16;
begin
   Put_Line (Boolean'Image (EB_2_UE (1) = One));
   Put_Line (Boolean'Image (EB_2_UE (8) = Eight));
   Put_Line (Boolean'Image (EB_2_UE (128) = One_Twenty_Eight));
   Put_Line (Boolean'Image (UE_2_EB (Four) = 4));
   Put_Line (Boolean'Image (UE_2_EB (Sixty_Four) = 64));

   S := 2#0011_0000_0111_0111#;
   B := S16_2_B16 (S);
   Put_Line (Boolean'Image (B = (Character'Val (119), Character'Val (48))));
   Put_Line (Boolean'Image (B16_2_S16 (B) = S));

   B := (Character'Val (60), Character'Val (85));
   Put_Line (Boolean'Image (B16_2_S16 (B) = 2#0101_0101_0011_1100#));
end Unchecked_Conversion_Ops;
