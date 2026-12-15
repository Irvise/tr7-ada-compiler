with Ada.Text_IO; use Ada.Text_IO;

procedure Classwide_Conversion is
   type Root is tagged record
      X : Integer := 1;
   end record;
   type Child is new Root with record
      Y : Integer := 2;
   end record;

   R : Root;
   C : Child;
   RC : Root'Class := C;
   CC : Child'Class := C;
   RC2 : Root'Class := R;
begin
   Put_Line (Integer'Image (RC.X));
   CC := Child'Class (RC);
   Put_Line (Integer'Image (CC.Y));
   begin
      CC := Child'Class (RC2);
      Put_Line ("bad");
   exception
      when Constraint_Error => Put_Line ("tag-error");
   end;
   Put_Line (Integer'Image (RC2.X));
end Classwide_Conversion;
