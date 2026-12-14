with Ada.Text_IO; use Ada.Text_IO;

procedure Protected_Objects is
   protected type Counter is
      procedure Add (N : Integer);
      function Value return Integer;
      function Doubled return Integer;
      entry Wait_Until_Ready;
   private
      Count : Integer := 0;
   end Counter;

   protected body Counter is
      procedure Add (N : Integer) is
      begin
         Count := Count + N;
      end Add;

      function Value return Integer is
      begin
         return Count;
      end Value;

      function Doubled return Integer is
      begin
         return Value * 2;
      end Doubled;

      entry Wait_Until_Ready when Count >= 2 is
      begin
         null;
      end Wait_Until_Ready;
   end Counter;

   C : Counter;
   D : Counter;
begin
   C.Add (3);
   C.Wait_Until_Ready;
   D.Add (1);
   D.Add (1);
   Put_Line (Integer'Image (C.Value));
   Put_Line (Integer'Image (C.Doubled));
   Put_Line (Integer'Image (D.Value));
end Protected_Objects;
