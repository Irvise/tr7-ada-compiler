with Ada.Characters.Handling;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Strings.Maps;
with Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;

procedure Mapping_Function is
   Ptr : Ada.Strings.Maps.Character_Mapping_Function :=
           Ada.Characters.Handling.To_Lower'Access;
   U   : Ada.Strings.Unbounded.Unbounded_String :=
           Ada.Strings.Unbounded.To_Unbounded_String ("ABABABA");
begin
   Put_Line (Boolean'Image
             (Ada.Strings.Fixed.Index ("THE RAIN", "ain",
                                       Ada.Strings.Forward, Ptr) = 6));
   Put_Line (Natural'Image
             (Ada.Strings.Fixed.Count ("ABABABA", "aba", Ptr)));
   Put_Line (Ada.Strings.Fixed.Translate ("ALL UPPER", Ptr));
   Put_Line (Natural'Image
             (Ada.Strings.Unbounded.Count (U, "aba", Ptr)));
   Put_Line (Ada.Strings.Unbounded.To_String
             (Ada.Strings.Unbounded.Translate (U, Ptr)));
end Mapping_Function;
