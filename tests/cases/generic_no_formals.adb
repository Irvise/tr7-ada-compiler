with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_No_Formals is
   package PKG is
      type LP is limited private;
      function EQ (L, R : LP) return Boolean;
      generic
      procedure P20 (X : OUT LP);
      VAL1 : constant LP;
   private
      type LP is new Integer;
      VAL1 : constant LP := LP (3);
   end PKG;

   VAR : PKG.LP;

   package body PKG is
      procedure P20 (X : OUT LP) is
      begin
         X := 3;
      end P20;

      function EQ (L, R : LP) return Boolean is
      begin
         return L = R;
      end EQ;
   begin
      VAR := LP (0);
   end PKG;

   procedure NP20 is new PKG.P20;
   use PKG;
begin
   NP20 (VAR);
   Put_Line (Boolean'Image (PKG.EQ (VAR, PKG.VAL1)));
end Generic_No_Formals;
