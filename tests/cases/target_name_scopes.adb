with Ada.Text_IO; use Ada.Text_IO;

procedure Target_Name_Scopes is
   function Double (X : Integer) return Integer is
   begin
      return X * 2;
   end Double;

   X : Integer := 5;
begin
   X := @ + Double (3);
   X := Double (@);
   Put_Line (Integer'Image (X));
end Target_Name_Scopes;
