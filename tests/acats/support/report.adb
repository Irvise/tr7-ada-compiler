with Ada.Text_IO; use Ada.Text_IO;

package body Report is
   Failed_Flag : Boolean := False;
   Not_Applicable_Flag : Boolean := False;

   procedure Test (Name : String; Descr : String) is
   begin
      Failed_Flag := False;
      Not_Applicable_Flag := False;
      Put_Line ("TEST " & Name);
      if Descr'Length > 0 then
         Put_Line ("DESCRIPTION " & Descr);
      end if;
   end Test;

   procedure Failed (Descr : String) is
   begin
      Failed_Flag := True;
      Put_Line ("FAILED " & Descr);
   end Failed;

   procedure Not_Applicable (Descr : String) is
   begin
      Not_Applicable_Flag := True;
      Put_Line ("NOT APPLICABLE " & Descr);
   end Not_Applicable;

   procedure Comment (Descr : String) is
   begin
      Put_Line ("COMMENT " & Descr);
   end Comment;

   procedure Special_Action (Descr : String) is
   begin
      Put_Line ("SPECIAL ACTION " & Descr);
   end Special_Action;

   procedure Result is
   begin
      if Failed_Flag then
         Put_Line ("FAILED");
      elsif Not_Applicable_Flag then
         Put_Line ("NOT APPLICABLE");
      else
         Put_Line ("PASSED");
      end if;
   end Result;

   function Ident_Int (X : Integer) return Integer is
   begin
      return X;
   end Ident_Int;

   function Ident_Bool (X : Boolean) return Boolean is
   begin
      return X;
   end Ident_Bool;

   function Ident_Char (X : Character) return Character is
   begin
      return X;
   end Ident_Char;

   function Ident_Str (X : String) return String is
   begin
      return X;
   end Ident_Str;

   function Ident_Wide_Char (X : Wide_Character) return Wide_Character is
   begin
      return X;
   end Ident_Wide_Char;

   function Ident_Wide_Str (X : Wide_String) return Wide_String is
   begin
      return X;
   end Ident_Wide_Str;

   function Equal (X, Y : Integer) return Boolean is
   begin
      return X = Y;
   end Equal;

   function Legal_File_Name return String is
   begin
      return "tr7_ada_test.tmp";
   end Legal_File_Name;

   function Legal_File_Name (Nam : String) return String is
   begin
      return "tr7_ada_" & Nam & ".tmp";
   end Legal_File_Name;

   function Legal_File_Name (Nam : Integer) return String is
   begin
      return "tr7_ada_test" & Integer'Image (Nam) & ".tmp";
   end Legal_File_Name;

end Report;
