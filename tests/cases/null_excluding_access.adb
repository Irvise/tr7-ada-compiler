with Ada.Text_IO; use Ada.Text_IO;

procedure Null_Excluding_Access is
   type Doggie is tagged record
      Cnt : Natural;
   end record;
   type Kitty is record
      Cnt : Natural;
   end record;

   type Doggie_Access is access all Doggie;
   type Kitty_Access is access all Kitty;

   D : aliased Doggie := (Cnt => 4);
   K : aliased Kitty := (Cnt => 8);
   P : Doggie_Access := D'Access;
   Q : Kitty_Access := K'Access;

   procedure Controlled (X : access Doggie) is
   begin
      Put_Line (Integer'Image (X.Cnt));
   end Controlled;

   procedure Exclude (X : not null access Kitty) is
   begin
      Put_Line (Integer'Image (X.Cnt));
   end Exclude;

   procedure Include (X : access Kitty) is
   begin
      Put_Line (Integer'Image (X.Cnt));
   end Include;
begin
   Controlled (P);
   Exclude (Q);
   Include (Q);
   P := null;
   Q := null;
   begin
      Controlled (P);
      Put_Line ("ctrl-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("ctrl-ce");
   end;
   begin
      Exclude (Q);
      Put_Line ("exclude-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("exclude-ce");
   end;
   begin
      Include (Q);
      Put_Line ("include-no-ce");
   exception
      when Constraint_Error =>
         Put_Line ("include-ce");
   end;
end Null_Excluding_Access;
