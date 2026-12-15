with Ada.Text_IO; use Ada.Text_IO;

procedure Allocator_Discriminant_Defaults is
   type Rec (A : Integer := 5; B : Integer := 6) is record
      C : Integer := 7;
   end record;
   subtype Fixed_Rec is Rec (2, 3);
   type Rec_Access is access Rec;
   V1 : Rec_Access;
   V2 : Rec_Access;

begin
   V1 := new Rec;
   V2 := new Fixed_Rec;
   Put_Line (Integer'Image (V1.A) & "," & Integer'Image (V1.B) & "," &
             Integer'Image (V1.C));
   Put_Line (Integer'Image (V2.A) & "," & Integer'Image (V2.B) & "," &
             Integer'Image (V2.C));
end Allocator_Discriminant_Defaults;
