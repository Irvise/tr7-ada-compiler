with Ada.Text_IO; use Ada.Text_IO;

procedure Qualified_Expr_As_Name is
   subtype Idx is Natural range 0 .. 9;
   type Text_Ptr is access all String;
   type Info is record
      Text : Text_Ptr;
      Len : Natural := 0;
   end record;

   function Get (N : Idx) return Info is
      Data : array (Idx) of Info :=
        (1 => (Text => new String'("alpha"), Len => 5),
         others => (Text => new String'(""), Len => 0));
   begin
      return Data (N);
   end Get;

   function Get (N : Idx) return Text_Ptr is
   begin
      return Get (N).Text;
   end Get;

   T : Text_Ptr renames Text_Ptr'(Get (1));
   L : Natural renames Natural'(Get (1).Len);
begin
   Put_Line (String'(Get (1).all)(1 .. 5));
   Put_Line (Natural'Image (L));
   Put_Line (Text_Ptr'(Get (1)).all);
   T (2 .. 4) := "xyz";
   Put_Line (Get (1).all);
end Qualified_Expr_As_Name;
