with Ada.Text_IO; use Ada.Text_IO;

procedure Derived_Returns is

   package P is
      type T is range 1 .. 10;
      Default : T := 5;
      function F (X : T := Default) return T;
   end P;

   package body P is
      function F (X : T := Default) return T is
      begin
         return X;
      end F;
   end P;

   use P;

   type New_T is new T;
   D : New_T := F;

   function Inc (X : Integer) return Integer is
   begin
      return X + 1;
   end Inc;

   function Inc_Renamed (X : Integer) return Integer renames Inc;

   function Make (N : Integer) return String is
   begin
      return Result : String (1 .. N) do
         for I in Result'Range loop
            Result (I) := 'x';
         end loop;
      end return;
   end Make;

begin
   Put_Line (Integer'Image (Integer (D)));
   Put_Line (Integer'Image (Inc_Renamed (4)));
   Put_Line (Make (3));
end Derived_Returns;
