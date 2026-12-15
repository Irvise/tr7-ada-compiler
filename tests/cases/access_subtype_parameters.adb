with Ada.Text_IO; use Ada.Text_IO;

procedure Access_Subtype_Parameters is
   type AST is access String;
   subtype AST_3 is AST (1 .. 3);
   subtype AST_5 is AST (3 .. 5);
   X : AST_3 := new String'(1 .. 3 => 'A');

   procedure Take_5 (V : IN OUT AST_5) is
   begin
      V := new String'(3 .. 5 => 'C');
      Put_Line ("take5-body");
   end Take_5;

   procedure Replace (V : IN OUT AST) is
   begin
      V := new String'(3 .. 5 => 'C');
      Put_Line ("replace-body");
   end Replace;
begin
   begin
      Take_5 (AST_5 (X));
      Put_Line ("missing-before");
   exception
      when Constraint_Error => Put_Line ("before-constraint");
   end;

   begin
      Replace (AST (X));
      Put_Line ("missing-after");
   exception
      when Constraint_Error => Put_Line ("after-constraint");
   end;
end Access_Subtype_Parameters;
