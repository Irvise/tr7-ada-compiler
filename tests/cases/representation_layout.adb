with Ada.Text_IO; use Ada.Text_IO;
procedure Rep_Layout is
   type Rec is record
      Bit_0 : Boolean;
      Bit_1 : Boolean;
   end record;
   for Rec use record
      Bit_0 at 0 range 0 .. 0;
      Bit_1 at 0 range 4 .. 4;
   end record;
   R : Rec := (False, True);
   type Tenths is delta 0.1 range 0.0 .. 10.0;
   for Tenths'Small use 1.0 / 32.0;
   type Root is tagged null record;
   for Root'External_Tag use "My_Root";
   type Half_Stuff is array (1 .. 16) of Boolean;
   for Half_Stuff'Component_Size use 8;
   H : Half_Stuff := (others => False);
begin
   Put_Line(Integer'Image(R.Bit_0'Position));
   Put_Line(Integer'Image(R.Bit_0'First_Bit));
   Put_Line(Integer'Image(R.Bit_1'Last_Bit));
   Put_Line(Boolean'Image(Tenths'Small = 1.0 / 32.0));
   Put_Line(Root'External_Tag);
   Put_Line(Integer'Image(Half_Stuff'Component_Size));
   Put_Line(Integer'Image(H'Size));
end Rep_Layout;
