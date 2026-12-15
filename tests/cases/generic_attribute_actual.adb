with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Attribute_Actual is
   generic
      type I is (<>);
      W : Integer;
   procedure P;

   procedure P is
   begin
      Put_Line (Integer'Image (I'Width) & Integer'Image (W));
   end P;

   procedure PI is new P (Integer, Integer'Width);
begin
   PI;
end Generic_Attribute_Actual;
