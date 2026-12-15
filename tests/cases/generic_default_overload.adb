with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Default_Overload is
   function F (X : Integer) return Integer is
   begin
      return X + 1;
   end F;

   function F (X : Float) return Integer is
   begin
      return Integer (X);
   end F;

   generic
      with function F (X : Integer) return Integer is <>;
   procedure P;

   procedure P is
   begin
      Put_Line (Integer'Image (F (7)));
   end P;

   procedure Inst is new P;
begin
   Inst;
end Generic_Default_Overload;
