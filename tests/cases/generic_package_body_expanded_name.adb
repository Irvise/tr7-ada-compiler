with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Package_Body_Expanded_Name is
   procedure Add_Two (Value : in Integer; Result : out Integer) is
   begin
      Result := Value + 2;
   end Add_Two;

   generic
      type T is range <>;
      First : T;
      with procedure Change (Input : in T; Output : out T);
   package Outer is
      V : T := First;
      function Inner_Value return T;
   end Outer;

   package body Outer is
      Local : T := First;

      generic
         Init : T;
      package Inner is
         W : T := Init;
      end Inner;

      package New_Inner is new Inner (Init => First + 1);
      function Inner_Value return T is
      begin
         return New_Inner.W;
      end Inner_Value;

      procedure Bump is
      begin
         Change (Input => Local, Output => Local);
         Outer.Change (Input => Outer.Local, Output => Outer.Local);
      end Bump;
   begin
      Bump;
   end Outer;

   package I is new Outer (T => Integer, First => 5, Change => Add_Two);
begin
   Put_Line (Integer'Image (I.V) & Integer'Image (I.Inner_Value));
end Generic_Package_Body_Expanded_Name;
