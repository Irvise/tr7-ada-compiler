with Ada.Text_IO; use Ada.Text_IO;

procedure Derived_Task_Entry_Rename is
   package PKG is
      type LP is limited private;
      task P20 is
         entry TP20 (X : OUT LP);
         entry RESET (X : OUT LP);
      end P20;
      function EQ (L, R : LP) return Boolean;
      VAL1 : constant LP;
   private
      type LP is new Integer;
      VAL1 : constant LP := LP (3);
   end PKG;

   VAR : PKG.LP;

   package body PKG is
      task body P20 is
      begin
         loop
            select
               accept TP20 (X : OUT LP) do
                  X := 3;
               end TP20;
            or
               accept RESET (X : OUT LP) do
                  X := 0;
               end RESET;
            or
               terminate;
            end select;
         end loop;
      end P20;

      function EQ (L, R : LP) return Boolean is
      begin
         return L = R;
      end EQ;
   begin
      VAR := LP (0);
   end PKG;

   package PKG1 is
      procedure P21 (X : OUT PKG.LP) renames PKG.P20.TP20;
   end PKG1;
begin
   PKG.P20.TP20 (VAR);
   Put_Line (Boolean'Image (PKG.EQ (VAR, PKG.VAL1)));
   PKG.P20.RESET (VAR);
   PKG1.P21 (VAR);
   Put_Line (Boolean'Image (PKG.EQ (VAR, PKG.VAL1)));
end Derived_Task_Entry_Rename;
