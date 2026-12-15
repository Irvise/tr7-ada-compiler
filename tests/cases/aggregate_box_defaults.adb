with Ada.Text_IO; use Ada.Text_IO;

procedure Aggregate_Box_Defaults is
   C : Integer := 0;

   function Init return Integer is
   begin
      C := C + 1;
      return 7;
   end Init;

   type Rec is record
      A : Integer := Init;
      B : Character := 'Z';
   end record;

   type A1 is array (1 .. 5) of Rec;
   type A2 is array (1 .. 2, 1 .. 3) of Rec;
   X : A1;
   Y : A2;

   procedure Show (A : Integer; B : Integer := 10; C : Integer := 20) is
   begin
      Put_Line (Integer'Image (A) & "," & Integer'Image (B) & "," &
                Integer'Image (C));
   end Show;
begin
   C := 0;
   X := (2 .. 4 => <>, others => (A => 1, B => 'A'));
   Put_Line (Integer'Image (C) & "," & Integer'Image (X (3).A) & "," &
             X (3).B);
   C := 0;
   Y := (others => (others => <>));
   Put_Line (Integer'Image (C) & "," & Integer'Image (Y (2, 3).A));
   Show (1);
   Show (2, B => 30);
end Aggregate_Box_Defaults;
