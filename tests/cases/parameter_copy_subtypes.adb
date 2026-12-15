with Ada.Text_IO; use Ada.Text_IO;

procedure Parameter_Copy_Subtypes is
   subtype Small is Integer range -10 .. 10;
   subtype Wider is Integer range -20 .. 20;
   W : Wider := 20;

   type Acc is access Integer;
   A : Acc := new Integer'(1);
   E : exception;

   procedure Set_Small (X : OUT Small) is
   begin
      X := -10;
   end Set_Small;

   procedure Check_Copy (X : IN OUT Wider) is
   begin
      if X /= 20 then
         Put_Line ("bad-copy-in");
      end if;
      X := 10;
      Put_Line ("inout-called");
   end Check_Copy;

   procedure Raise_After_Assign (X : IN OUT Acc) is
   begin
      X := new Integer'(2);
      raise E;
   end Raise_After_Assign;
begin
   Set_Small (Small (W));
   Put_Line (Boolean'Image (W = -10));
   W := 20;
   Set_Small (W);
   Put_Line (Boolean'Image (W = -10));
   W := 20;
   begin
      Check_Copy (W);
      Put_Line (Boolean'Image (W = 10));
   exception
      when Constraint_Error => Put_Line ("inout-constraint");
   end;
   begin
      Raise_After_Assign (A);
   exception
      when E => Put_Line (Boolean'Image (A.all = 1));
   end;
end Parameter_Copy_Subtypes;
