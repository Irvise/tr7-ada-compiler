with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Toplevel_Spec is
   generic
      with function F (X : Integer) return Integer is <>;
   package Wrap is
      function Apply (X : Integer) return Integer;
   end Wrap;

   package body Wrap is
      function Apply (X : Integer) return Integer is
      begin
         return F (X);
      end Apply;
   end Wrap;

   function Inc (X : Integer) return Integer is
   begin
      return X + 1;
   end Inc;

   package W is new Wrap (F => Inc);
begin
   Put_Line (Integer'Image (W.Apply (4)));
end Generic_Toplevel_Spec;
