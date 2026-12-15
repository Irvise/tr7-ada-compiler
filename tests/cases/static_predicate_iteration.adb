with Ada.Text_IO; use Ada.Text_IO;

procedure Static_Predicate_Iteration is
   subtype Small is Integer range 0 .. 20;
   subtype Zero is Integer
      with Static_Predicate => Zero = 0;
   subtype Even is Small
      with Static_Predicate => Even in 0 | 2 | 4 | 6 | 8 | 10;
   subtype Tiny is Even range 2 .. 6;
   subtype Picked is Even
      with Static_Predicate => Picked in 2 | 6 | 10;

   type Colors is (Red, Green, Blue, Yellow, Black);
   subtype Primary is Colors
      with Static_Predicate => Primary in Red | Blue;
   subtype Range_Colors is Colors
      with Static_Predicate => Range_Colors in Green .. Yellow;

   type Mod8 is mod 8;
   subtype Mult3 is Mod8
      with Static_Predicate => Mult3 in 0 | 3 | 6;

   type Base_Array is array (Positive range <>) of Small'Base;
   Data : constant Base_Array := (0, 2, 4, 6, 8, 10);
   X : Small'Base := 20;
begin
   for I in Zero loop
      Put_Line ("Z" & Integer'Image (I));
   end loop;
   for I in Even loop
      Put_Line ("E" & Integer'Image (I));
   end loop;
   for I in reverse Even loop
      Put_Line ("R" & Integer'Image (I));
   end loop;
   for I in Tiny loop
      Put_Line ("T" & Integer'Image (I));
   end loop;
   for I in reverse Picked loop
      Put_Line ("P" & Integer'Image (I));
   end loop;
   for C in Primary loop
      Put_Line ("C" & Colors'Image (C));
   end loop;
   for C in reverse Range_Colors loop
      Put_Line ("D" & Colors'Image (C));
   end loop;
   for M in Mult3 loop
      Put_Line ("M" & Integer'Image (Integer (M)));
   end loop;
   Put_Line (Integer'Image (Data (6)) & Integer'Image (X));
   if 1 in Even or 0 not in Zero or 3 not in Mult3 then
      Put_Line ("bad");
   else
      Put_Line ("ok");
   end if;
end Static_Predicate_Iteration;
