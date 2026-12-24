with Ada.Text_IO; use Ada.Text_IO;

procedure Labeled_Block_Task_Master is
   Done : Boolean := False;
begin
   L : declare
      task T is
         entry E;
      end T;

      task body T is
      begin
         accept E;
         Done := True;
      end T;
   begin
      T.E;
   end L;
   Put_Line (Boolean'Image (Done));
end Labeled_Block_Task_Master;
