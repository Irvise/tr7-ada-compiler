with Ada.Text_IO; use Ada.Text_IO;

procedure Overloaded_Distinct_Record_Extensions is
   type Root is tagged record
      A : Integer := 1;
   end record;
   type Left_Parent is new Root with record
      Period : Integer := 2;
   end record;
   type Right_Parent is new Root with record
      Period : Integer := 3;
   end record;
   type Left_Child is new Left_Parent with record
      Flag : Boolean := False;
   end record;
   type Right_Child is new Right_Parent with record
      Flag : Boolean := False;
   end record;

   function Which (X : Left_Child) return Integer is
   begin
      return X.Period;
   end Which;

   function Which (X : Right_Child) return Integer is
   begin
      return X.Period + 10;
   end Which;

   L : Left_Child;
   R : Right_Child;
begin
   Put_Line (Integer'Image (Which (L)));
   Put_Line (Integer'Image (Which (R)));
end Overloaded_Distinct_Record_Extensions;
