with Ada.Text_IO; use Ada.Text_IO;

procedure Access_Subprogram is
   type Null_Ref is access procedure;
   type Proc_Ref is access procedure (X : in out Integer);
   type Func_Ref is access function (X : Integer) return Integer;
   N : Null_Ref;
   P : Proc_Ref;
   F : Func_Ref;
   V : Integer := 5;

   procedure Inc (X : in out Integer) is
   begin
      X := X + 1;
   end Inc;

   function Double (X : Integer) return Integer is (2 * X);

   protected Obj is
      procedure Bump;
      function Get return Integer;
   private
      Value : Integer := 0;
   end Obj;

   protected body Obj is
      procedure Bump is
      begin
         Value := Value + 3;
      end Bump;
      function Get return Integer is
      begin
         return Value;
      end Get;
   end Obj;

   type Prot_Proc_Ref is access protected procedure;
   PP : Prot_Proc_Ref;
begin
   Put_Line (Boolean'Image (N = null) & "," & Boolean'Image (P = null) &
             "," & Boolean'Image (F = null));
   begin
      N.all;
      Put_Line ("no-null-ce");
   exception
      when Constraint_Error =>
         Put_Line ("null-ce");
   end;
   P := Inc'Access;
   P.all (V);
   F := Double'Access;
   Put_Line (Integer'Image (V) & "," & Integer'Image (F (6)));
   PP := Obj.Bump'Access;
   PP.all;
   Put_Line (Integer'Image (Obj.Get));
   P := null;
   Put_Line (Boolean'Image (P = null) & "," & Boolean'Image (N = null));
end Access_Subprogram;
