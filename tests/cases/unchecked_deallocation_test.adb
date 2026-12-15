with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
with Ada.Unchecked_Deallocation;

procedure Unchecked_Deallocation_Test is
   type C is new Ada.Finalization.Controlled with record
      V : Integer := 0;
   end record;

   procedure Finalize (X : in out C) is
   begin
      Put_Line ("finalized");
   end Finalize;

   type C_Ptr is access C;
   type I_Ptr is access Integer;

   procedure Free_C is new Ada.Unchecked_Deallocation
     (Object => C, Name => C_Ptr);
   procedure Free_I is new Ada.Unchecked_Deallocation (Integer, I_Ptr);

   A : I_Ptr := new Integer'(5);
   B : C_Ptr := new C;
begin
   Put_Line (Integer'Image (A.all));
   Free_I (A);
   Put_Line (Boolean'Image (A = null));
   Free_C (B);
   Put_Line (Boolean'Image (B = null));
end Unchecked_Deallocation_Test;
