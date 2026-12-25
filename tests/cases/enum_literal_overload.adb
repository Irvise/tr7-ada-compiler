with Ada.Text_IO; use Ada.Text_IO;
procedure Enum_Literal_Overload is
   type E is (A, B, C);
   V : E := C;
   function B return Boolean is
   begin
      return False;
   end B;
begin
   if V = B then
      Put_Line ("bad1");
   else
      Put_Line ("ok1");
   end if;
   V := B;
   if V /= B then
      Put_Line ("bad2");
   else
      Put_Line ("ok2");
   end if;
end Enum_Literal_Overload;
