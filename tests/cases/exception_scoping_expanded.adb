with Ada.Text_IO; use Ada.Text_IO;

procedure Exception_Scoping_Expanded is
   Outer_Error : exception;
   Flow : Integer := 0;

   procedure Outer is
      Local_Error : exception;

      procedure Inner is
         Local_Error : exception;
      begin
         raise Local_Error;
      exception
         when Outer.Local_Error =>
            Flow := Flow + 1000;
         when Local_Error =>
            Flow := Flow + 1;
            begin
               raise Outer.Local_Error;
            exception
               when Local_Error =>
                  Flow := Flow + 1000;
               when Outer.Local_Error =>
                  Flow := Flow + 10;
            end;
      end Inner;
   begin
      Inner;
   exception
      when Local_Error =>
         Flow := Flow + 100;
   end Outer;
begin
   Outer;
   Put_Line (Integer'Image (Flow));
end Exception_Scoping_Expanded;
