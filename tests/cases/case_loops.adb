with Ada.Text_IO; use Ada.Text_IO;

procedure Case_Loops is
   type E1 is (A, B, C, D, E, F, G, H);
   type E2 is (A, B, C, D, F, E, G, H);
   type CH is ('A', 'B', 'D', 'C', Z, X, D, A, C);
   type E3 is (False, True);
   type DB is new Boolean;
   type DB2 is new DB;
   subtype Small is Integer range 1 .. 4;

   function Tag (X : E1) return Integer is
   begin
      return E1'Pos (X);
   end Tag;

   function Tag (X : E2) return Integer is
   begin
      return 100 + E2'Pos (X);
   end Tag;

   function Grade (X : E1) return Integer is
   begin
      case X is
         when D => return 1;
         when E => return 2;
         when F => return 3;
         when G => return 4;
         when others => return 0;
      end case;
   end Grade;

   Sum : Integer := 0;
   Count : Integer := 0;
begin
   for I in E1 range D .. G loop
      Sum := Sum + Tag (I);
   end loop;
   Put_Line (Integer'Image (Sum));

   for I in E1 range D .. G loop
      Count := Count + Grade (I);
   end loop;
   Put_Line (Integer'Image (Count));

   Count := 0;
   for I in 'A' .. CH'(Z) loop
      Count := Count + 1;
   end loop;
   Put_Line (Integer'Image (Count));

   Count := 0;
   for I in DB range False .. True loop
      Count := Count + 1;
   end loop;
   Put_Line (Integer'Image (Count));

   Count := 0;
   for I in E3 range False .. True loop
      Count := Count + 1;
   end loop;
   Put_Line (Integer'Image (Count));

   Count := 0;
   for I in DB2 loop
      Count := Count + 1;
   end loop;
   Put_Line (Integer'Image (Count));

   begin
      for I in Small range 3 .. 10 loop
         Count := Count + 1;
      end loop;
      Put_Line ("unexpected");
   exception
      when Constraint_Error => Put_Line ("constraint");
   end;
end Case_Loops;
