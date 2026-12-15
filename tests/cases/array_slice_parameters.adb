with Ada.Text_IO; use Ada.Text_IO;

procedure Array_Slice_Parameters is
   type UArr is array (Integer range <>) of Integer;
   A : UArr (1 .. 5) := (1 .. 3 => 7, 4 .. 5 => 9);

   procedure Set_Fives (S : IN OUT UArr) is
   begin
      for I in 3 .. 4 loop
         S (I) := 5;
      end loop;
   end Set_Fives;

   procedure Set_Threes (S : OUT UArr) is
   begin
      for I in S'Range loop
         S (I) := 3;
      end loop;
   end Set_Threes;
begin
   Set_Fives (A (3 .. 4));
   Put_Line (Integer'Image (A (2)) & Integer'Image (A (3)) &
             Integer'Image (A (4)) & Integer'Image (A (5)));
   Set_Threes (A (3 .. 4));
   Put_Line (Integer'Image (A (2)) & Integer'Image (A (3)) &
             Integer'Image (A (4)) & Integer'Image (A (5)));
end Array_Slice_Parameters;
