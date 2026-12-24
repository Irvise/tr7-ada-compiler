with Ada.Text_IO; use Ada.Text_IO;

procedure Representation_Inheritance is
   type Parent_Int is range -100 .. 100;
   for Parent_Int'Size use 9;
   subtype Sub_Int is Parent_Int;
   type Derived_Int is new Parent_Int;

   type Parent_Fixed is delta 1.0 range 0.0 .. 100.0;
   for Parent_Fixed'Small use 0.25;
   type Derived_Fixed is new Parent_Fixed;

   type Parent_Access is access String;
   type Early_Derived is new Parent_Access;
   for Parent_Access'Storage_Size use 512;
   type Late_Derived is new Parent_Access;

   OK : Boolean := True;
begin
   Put_Line (Integer'Image (Sub_Int'Size) & Integer'Image (Derived_Int'Size));
   Put_Line (Boolean'Image (Parent_Fixed'Small = Derived_Fixed'Small));
   OK := Parent_Access'Storage_Size = Early_Derived'Storage_Size and then
         Parent_Access'Storage_Size = Late_Derived'Storage_Size;
   Put_Line (Boolean'Image (OK));
end Representation_Inheritance;
