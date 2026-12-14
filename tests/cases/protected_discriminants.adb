with Ada.Text_IO; use Ada.Text_IO;

procedure Protected_Discriminants is
   protected type Gate (Limit : Integer := 1) is
      entry Enter;
      procedure Leave;
      function Count return Integer;
   private
      Current : Integer := 0;
   end Gate;

   protected body Gate is
      entry Enter when Current < Limit is
      begin
         Current := Current + 1;
      end Enter;

      procedure Leave is
      begin
         Current := Current - 1;
      end Leave;

      function Count return Integer is
      begin
         return Current;
      end Count;
   end Gate;

   G : Gate (2);
begin
   G.Enter;
   G.Enter;
   Put_Line (Integer'Image (G.Count));
   G.Leave;
   Put_Line (Integer'Image (G.Count));
end Protected_Discriminants;
