with Ada.Text_IO; use Ada.Text_IO;
procedure Exception2 is
   E : exception;
begin
   begin
      begin
         raise E;
      exception
         when E => raise;
      end;
   exception
      when others => Put_Line ("outer caught");
   end;
   declare
      F : exception;
   begin
      raise F;
   exception
      when F => Put_Line ("block caught");
   end;
end Exception2;
