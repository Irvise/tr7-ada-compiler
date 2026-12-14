with Ada.Text_IO; use Ada.Text_IO;

procedure Fixed_Arithmetic is
   type F is delta 0.01 range -1000.0 .. 1000.0;
   type D is delta 0.1 digits 4;

   X : F := 1.23;
   Y : F := 2.34;
   Z : F;
   P : D := 12.3;
   Q : D := 4.5;
   R : D;
   V : Float := 2.0;
begin
   Z := X + Y;
   Put_Line ("add=" & Float'Image (Float (Z)));
   Z := X - Y;
   Put_Line ("sub=" & Float'Image (Float (Z)));
   Z := X * Y;
   Put_Line ("mul=" & Float'Image (Float (Z)));
   Z := X / Y;
   Put_Line ("div=" & Float'Image (Float (Z)));
   Z := X * 2;
   Put_Line ("muli=" & Float'Image (Float (Z)));
   Z := X * 2.0;
   Put_Line ("mulr=" & Float'Image (Float (Z)));
   Z := X / 2.0;
   Put_Line ("divr=" & Float'Image (Float (Z)));

   R := (P + Q) * P;
   Put_Line ("nested=" & Float'Image (Float (R)));
   R := P * Q;
   Put_Line ("chained=" & Float'Image (Float (R)));
   R := R / 3.0;
   Put_Line ("divr=" & Float'Image (Float (R)));

   Z := X * Y;
   Put_Line ("conv=" & Float'Image (Float (X * Y)));
   if X * Y = Z then
      Put_Line ("eq=TRUE");
   else
      Put_Line ("eq=FALSE");
   end if;
   Put_Line ("rel=" & Boolean'Image (X * Y > Z and then X * Y <= Z));

   V := 1.236;
   X := F (V);
   Y := F (V + 1.0);
   Z := X * Y;
   Put_Line ("converted=" & Float'Image (Float (Z)));
end Fixed_Arithmetic;
