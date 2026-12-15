with Ada.Text_IO; use Ada.Text_IO;

procedure Qualified_Record_Aggregate_Env is
   package P is
      subtype Int_Range is Integer range 0 .. 31;
      type Rec (C : Int_Range := 5) is record
         F : Int_Range;
         S : String (1 .. C);
      end record;
   end P;

   R : P.Rec := (3, 7, "ABC");
begin
   Put_Line (Integer'Image (Integer (R.C)) & Integer'Image (Integer (R.F)) &
             " " & R.S);
end Qualified_Record_Aggregate_Env;
