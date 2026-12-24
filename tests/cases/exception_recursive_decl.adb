with Ada.Text_IO; use Ada.Text_IO;

procedure Exception_Recursive_Decl is
   Flow : Integer := 0;

   procedure P (N : Integer) is
      Local_Error : exception;

      procedure Inner is
      begin
         P (N - 1);
      exception
         when Local_Error =>
            Flow := Flow + 100;
      end Inner;
   begin
      Flow := Flow + 1;
      if N = 0 then
         raise Local_Error;
      elsif N = 1 then
         Inner;
      end if;
   end P;
begin
   P (1);
   Put_Line (Integer'Image (Flow));
end Exception_Recursive_Decl;
