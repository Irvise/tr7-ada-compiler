with Ada.Text_IO; use Ada.Text_IO;

procedure Concat_Aggregate_Scalar_Context is
   type Arr is array (1 .. 3) of Integer;
   A : Arr := (1, 2, 3);
begin
   Put_Line (Boolean'Image (((1, 2) & A (3)) = A));
   Put_Line (Boolean'Image ((A (1) & (2, 3)) = A));
end Concat_Aggregate_Scalar_Context;
