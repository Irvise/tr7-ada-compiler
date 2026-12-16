with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Indefinite_Holders;

procedure Containers_Indefinite_Holders is
   package Holders is new Ada.Containers.Indefinite_Holders (String);

   A, B : Holders.Holder;
   use type Holders.Holder;

   procedure Update (Element : in out String) is
   begin
      Element := "Monkeys";
   end Update;
begin
   Put_Line (Boolean'Image (A.Is_Empty));
   A := Holders.To_Holder ("Rabbit");
   Put_Line (A.Element);
   Put_Line (Boolean'Image (A.Is_Empty));
   B := Holders.Copy (Source => A);
   Put_Line (Boolean'Image (A = B));

   A.Replace_Element (New_Item => "Ostrich");
   Put_Line (A.Element & ":" & B.Element);
   Put_Line (Boolean'Image (A = B));

   B.Assign (Source => A);
   B.Update_Element (Update'Access);
   Put_Line (B.Element);
   B.Clear;
   Put_Line (Boolean'Image (B.Is_Empty));
   B := Holders.To_Holder ("Rabbit");
   A.Move (Source => B);
   Put_Line (Boolean'Image (B.Is_Empty) & ":" & A.Element);

   declare
      R : Holders.Reference_Type := A.Reference;
      CR : Holders.Constant_Reference_Type := A.Constant_Reference;
   begin
      Put_Line (R.Element.all & ":" & CR.Element.all);
   end;

   A.Clear;
   Put_Line (Boolean'Image (A.Is_Empty));
end Containers_Indefinite_Holders;
