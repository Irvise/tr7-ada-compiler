with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Nested_Exception_Identity is
   generic
      type T is private;
   package G is
      package Inner is
         E : exception;
      end Inner;
      procedure Raise_Nested;
   end G;
   package body G is
      procedure Raise_Nested is
      begin
         raise Inner.E;
      end Raise_Nested;
   end G;
   package G1 is new G (Integer);
   package G2 is new G (Integer);
begin
   begin
      raise G1.Inner.E;
   exception
      when G2.Inner.E => Put_Line ("WRONG");
      when G1.Inner.E => Put_Line ("OK");
   end;
   begin
      G1.Raise_Nested;
   exception
      when G2.Inner.E => Put_Line ("WRONG");
      when G1.Inner.E => Put_Line ("OK");
   end;
end Generic_Nested_Exception_Identity;
