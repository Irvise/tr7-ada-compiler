with Ada.Text_IO;

procedure For_Of_Return is
   type Arr is array (1 .. 3) of Integer;
   A : Arr := (1, 2, 3);

   function First_Of return Integer is
   begin
      for X of A loop
         return X;
      end loop;
      return 0;
   end First_Of;

begin
   Ada.Text_IO.Put_Line (Integer'Image (First_Of));
end For_Of_Return;
