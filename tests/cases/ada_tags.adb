with Ada.Tags; use Ada.Tags;
with Ada.Text_IO; use Ada.Text_IO;

procedure Ada_Tags is
   type Root is tagged null record;
   type Child is new Root with null record;

   R : Root'Class := Root'(null record);
   C : Root'Class := Child'(null record);
begin
   Put_Line (Boolean'Image (R'Tag = Root'Tag));
   Put_Line (Boolean'Image (C'Tag = Child'Tag));
   Put_Line (Boolean'Image (R'Tag /= C'Tag));
   Put_Line (Boolean'Image (Expanded_Name (C'Tag) = "ADA_TAGS.CHILD"));

   begin
      declare
         Bad : Tag := Internal_Tag ("not a tag");
      begin
         Put_Line ("unexpected");
      end;
   exception
      when Tag_Error =>
         Put_Line ("tag error");
   end;
end Ada_Tags;
