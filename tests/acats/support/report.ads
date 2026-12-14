package Report is
   procedure Test (Name : String; Descr : String);
   procedure Failed (Descr : String);
   procedure Not_Applicable (Descr : String);
   procedure Comment (Descr : String);
   procedure Special_Action (Descr : String);
   procedure Result;

   function Ident_Int (X : Integer) return Integer;
   function Ident_Bool (X : Boolean) return Boolean;
   function Ident_Char (X : Character) return Character;
   function Ident_Str (X : String) return String;
   function Ident_Wide_Char (X : Wide_Character) return Wide_Character;
   function Ident_Wide_Str (X : Wide_String) return Wide_String;
   function Equal (X, Y : Integer) return Boolean;
   function Legal_File_Name return String;
   function Legal_File_Name (Nam : String) return String;
   function Legal_File_Name (Nam : Integer) return String;
end Report;
