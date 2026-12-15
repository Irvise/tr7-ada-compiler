with Ada.Text_IO; use Ada.Text_IO;

procedure Aliased_Parameter is
   X : aliased Integer := 5;

   procedure Bump (V : aliased in out Integer) is
   begin
      V := V + 1;
   end Bump;

   function Read (V : aliased in Integer) return Integer is
   begin
      return V;
   end Read;

begin
   Bump (X);
   Bump (X);
   Put_Line (Integer'Image (X));
   Put_Line (Integer'Image (Read (X)));
end Aliased_Parameter;
