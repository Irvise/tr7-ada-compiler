with Ada.Text_IO; use Ada.Text_IO;
procedure Nested is
   Base : Integer := 10;
   function Outer (N : Integer) return Integer is
      function Inner (M : Integer) return Integer is
      begin
         return M + Base + N;
      end Inner;
   begin
      return Inner (1);
   end Outer;
   function Even (N : Integer) return Boolean;
   function Odd (N : Integer) return Boolean is
   begin
      if N = 0 then return False; else return Even (N - 1); end if;
   end Odd;
   function Even (N : Integer) return Boolean is
   begin
      if N = 0 then return True; else return Odd (N - 1); end if;
   end Even;
begin
   Put_Line (Integer'Image (Outer (5)));
   Put_Line (Boolean'Image (Even (10)));
   Put_Line (Boolean'Image (Odd (7)));
end Nested;
