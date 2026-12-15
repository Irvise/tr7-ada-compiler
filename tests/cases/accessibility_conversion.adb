with Ada.Text_IO; use Ada.Text_IO;

procedure Accessibility_Conversion is
   package P is
      type D is array (1 .. 2) of Integer;
      X0 : aliased D;
      type Acc0 is access all D;
      A0 : Acc0;
      procedure Try0 (X : access D; R : out Integer);
      procedure TryLocal (X : access D; R : out Integer);
   end P;

   package body P is
      procedure Try0 (X : access D; R : out Integer) is
      begin
         A0 := Acc0 (X);
         R := 0;
      exception
         when Program_Error => R := 1;
      end Try0;

      procedure TryLocal (X : access D; R : out Integer) is
         type AccLocal is access all D;
         AL : AccLocal;
      begin
         AL := AccLocal (X);
         R := 0;
      exception
         when Program_Error => R := 1;
      end TryLocal;
   end P;

   X1 : aliased P.D;
   type Acc1 is access all P.D;
   A1 : Acc1;
   E0 : constant P.Acc0 := P.X0'Access;
   E1 : constant Acc1 := X1'Access;
   R : Integer := -1;

   procedure Try1 (X : access P.D; Result : out Integer) is
   begin
      A1 := Acc1 (X);
      Result := 0;
   exception
      when Program_Error => Result := 1;
   end Try1;

begin
   P.Try0 (P.X0'Access, R); Put_Line ("p0-" & Integer'Image (R));
   P.Try0 (X1'Access, R); Put_Line ("p1-" & Integer'Image (R));
   P.Try0 (E0, R); Put_Line ("p2-" & Integer'Image (R));
   P.Try0 (E1, R); Put_Line ("p3-" & Integer'Image (R));
   P.Try0 (new P.D, R); Put_Line ("p4-" & Integer'Image (R));
   P.TryLocal (P.X0'Access, R); Put_Line ("p5-" & Integer'Image (R));
   P.TryLocal (X1'Access, R); Put_Line ("p6-" & Integer'Image (R));
   P.TryLocal (E1, R); Put_Line ("p7-" & Integer'Image (R));
   P.TryLocal (new P.D, R); Put_Line ("p8-" & Integer'Image (R));

   Try1 (P.X0'Access, R); Put_Line ("m0-" & Integer'Image (R));
   Try1 (X1'Access, R); Put_Line ("m1-" & Integer'Image (R));
   Try1 (E0, R); Put_Line ("m2-" & Integer'Image (R));
   Try1 (E1, R); Put_Line ("m3-" & Integer'Image (R));
   Try1 (new P.D, R); Put_Line ("m4-" & Integer'Image (R));

   declare
      X2 : aliased P.D;
      type Acc2 is access all P.D;
      E2 : constant Acc2 := X2'Access;
   begin
      P.Try0 (X2'Access, R); Put_Line ("b0-" & Integer'Image (R));
      P.Try0 (E2, R); Put_Line ("b1-" & Integer'Image (R));
      P.Try0 (new P.D, R); Put_Line ("b2-" & Integer'Image (R));
      P.TryLocal (X2'Access, R); Put_Line ("b3-" & Integer'Image (R));
      P.TryLocal (E2, R); Put_Line ("b4-" & Integer'Image (R));
      P.TryLocal (new P.D, R); Put_Line ("b5-" & Integer'Image (R));
      Try1 (X2'Access, R); Put_Line ("b6-" & Integer'Image (R));
      Try1 (E2, R); Put_Line ("b7-" & Integer'Image (R));
      Try1 (new P.D, R); Put_Line ("b8-" & Integer'Image (R));
   end;
end Accessibility_Conversion;
