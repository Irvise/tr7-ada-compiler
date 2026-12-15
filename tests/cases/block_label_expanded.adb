with Ada.Text_IO; use Ada.Text_IO;

procedure Block_Label_Expanded is
begin
   BLK :
   declare
      X : Integer := 5;
      function Double (Y : Integer) return Integer is
      begin
         return Y * 2 + BLK.X;
      end Double;
      procedure Inner is
      begin
         Put_Line (Integer'Image (BLK.Double (3)));
      end Inner;
   begin
      Inner;
   end BLK;
end Block_Label_Expanded;
