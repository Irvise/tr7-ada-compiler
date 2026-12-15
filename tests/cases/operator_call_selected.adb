with Ada.Text_IO; use Ada.Text_IO;

procedure Operator_Call_Selected is
   type Ptr_Str is access String;
   Table : array (1 .. 2) of Ptr_Str;

   function "+" (A, B : String) return Ptr_Str is
   begin
      return Table (Character'Pos (A (1)) - Character'Pos ('A') + 1);
   end "+";

   S1 : String (1 .. 3) := "AAA";
begin
   Table (1) := new String'("ONE");
   Table (2) := new String'("TWO");
   Put_Line ("+" (S1, S1).all);
   S1 := "BBB";
   Put_Line ("+" (S1, S1).all);
end Operator_Call_Selected;
