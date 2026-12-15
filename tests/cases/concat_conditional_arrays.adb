with Ada.Text_IO; use Ada.Text_IO;
procedure Concat_Conditional_Arrays is
   subtype S is Integer range 1 .. 100;
   type Arr is array (S range <>) of Integer;
   A : Arr (2 .. 9) := (1, 2, 3, 4, 5, 6, 7, 8);
   procedure Show (X : Arr; F, L : Integer) is
   begin
      Put_Line (Integer'Image (X'First) & Integer'Image (X'Last) &
                Integer'Image (F) & Integer'Image (L));
   end Show;
   function Pick (X : Natural) return Integer is
   begin
      return
        (if X = 1 then 10
         elsif X = 2 then 20
         else 30);
   end Pick;
   type Small is array (Integer range <>) of Boolean;
   N : Small (9 .. 7);
   NB : Small := not N;
   type Pair is array (1 .. 2) of Integer;
   type PArr is array (Integer range <>) of Pair;
   P1 : PArr (1 .. 2) := ((1, 1), (2, 1));
   P2 : PArr (1 .. 2) := ((3, 1), (4, 1));
   P3 : PArr (1 .. 4);
   type Restricted is array (Boolean range <>) of Integer;
   R : Restricted (False .. True) := (others => 5);
begin
   Show (A (3 .. 5) & A (2 .. 3), 3, 7);
   Put_Line (Integer'Image (Pick (1)) & Integer'Image (Pick (2)) &
             Integer'Image (Pick (3)));
   Put_Line (Integer'Image (NB'First) & Integer'Image (NB'Last));
   P3 := P1 & P2;
   Put_Line (Integer'Image (P3 (1)(1)) & Integer'Image (P3 (4)(1)));
   Put_Line (Integer'Image (R (False)) & Integer'Image (R (True)));
   begin
      declare
         type Comp is ('A', 'B', 'C');
         type CArr is array (Positive range <>) of Comp range 'B' .. 'C';
         X : CArr (1 .. 2) := "BC";
      begin
         X := "BA";
         Put_Line ("unexpected");
      exception
         when Constraint_Error => Put_Line ("constraint");
      end;
   end;
end Concat_Conditional_Arrays;
