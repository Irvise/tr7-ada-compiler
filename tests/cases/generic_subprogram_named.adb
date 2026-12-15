with Ada.Text_IO; use Ada.Text_IO;
procedure Generic_Subprogram_Named is
   type E is ('A', 'B', C, D);
   subtype S is E range 'B' .. C;
   generic
      type T is (<>);
      STR : String;
   procedure P;
   procedure P is
   begin
      Put_Line (STR & ":" & Boolean'Image (T'First <= T'Last));
   end P;
   procedure PE is new P (E, STR => "E");
   procedure PS is new P (T => S, STR => "S");
begin
   PE;
   PS;
end Generic_Subprogram_Named;
