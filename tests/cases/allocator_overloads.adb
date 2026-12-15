with Ada.Text_IO; use Ada.Text_IO;

procedure Allocator_Overloads is
   type ACC1 is access Integer;
   type ACC2 is access Integer;
   A1 : ACC1 := null;
   A2 : ACC2 := null;

   type REC1 is record
      A : Integer;
   end record;
   type REC2 is record
      A : ACC2;
   end record;
   type AREC1 is access REC1;
   type AREC2 is access REC2;

   procedure PROC (A : ACC1) is
   begin
      Put_Line ("proc-acc" & Integer'Image (A.all));
   end PROC;

   procedure PROC (A : Integer) is
   begin
      Put_Line ("proc-int" & Integer'Image (A));
   end PROC;

   function FUNC (I : Integer) return AREC1 is
   begin
      Put_Line ("func1" & Integer'Image (I));
      return new REC1'(A => 0);
   end FUNC;

   function FUNC (I : Integer) return AREC2 is
   begin
      Put_Line ("func2" & Integer'Image (I));
      return new REC2'(A => null);
   end FUNC;

   Two : Integer := 2;
begin
   if A1 = new Integer'(1) then
      Put_Line ("bad-alloc1");
   end if;
   if A2 = new Integer'(2) then
      Put_Line ("bad-alloc2");
   end if;
   FUNC (1).A := Integer'(4);
   FUNC (Two).A := new Integer'(5);
   PROC (new Integer'(1));
   PROC (2);
   Put_Line ("done");
end Allocator_Overloads;
