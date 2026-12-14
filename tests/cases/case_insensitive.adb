with Ada.Strings;
with Ada.Strings.Bounded;
with Ada.Strings.Bounded.Equal_Case_Insensitive;
with Ada.Strings.Bounded.Less_Case_Insensitive;
with Ada.Strings.Equal_Case_Insensitive;
with Ada.Strings.Fixed;
with Ada.Strings.Fixed.Less_Case_Insensitive;
with Ada.Strings.Unbounded;
with Ada.Strings.Unbounded.Equal_Case_Insensitive;
with Ada.Text_IO; use Ada.Text_IO;

procedure Case_Insensitive is
   package B6 is new Ada.Strings.Bounded.Generic_Bounded_Length (6);
   function Eq is new Ada.Strings.Bounded.Equal_Case_Insensitive (B6);
   function Lt is new Ada.Strings.Bounded.Less_Case_Insensitive (B6);
   A : B6.Bounded_String := B6.To_Bounded_String ("Cow");
   B : B6.Bounded_String := B6.To_Bounded_String ("cow");
   U : Ada.Strings.Unbounded.Unbounded_String :=
         Ada.Strings.Unbounded.To_Unbounded_String ("PIG");
begin
   Put_Line (Boolean'Image
             (Ada.Strings.Equal_Case_Insensitive ("Cow", "cow")));
   Put_Line (Boolean'Image
             (Ada.Strings.Fixed.Less_Case_Insensitive ("cow", "PIG")));
   Put_Line (Boolean'Image (Eq (A, B)));
   Put_Line (Boolean'Image
             (Lt (B6.To_Bounded_String ("cow"),
                  B6.To_Bounded_String ("pig"))));
   Put_Line (Boolean'Image
             (Ada.Strings.Unbounded.Equal_Case_Insensitive
                (U, Ada.Strings.Unbounded.To_Unbounded_String ("pig"))));
end Case_Insensitive;
