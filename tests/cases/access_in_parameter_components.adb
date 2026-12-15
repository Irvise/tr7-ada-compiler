with Ada.Text_IO; use Ada.Text_IO;

procedure Access_In_Parameter_Components is
   type Ptr_Int is access Integer;
   PI : Ptr_Int := new Integer'(0);

   procedure P (X : IN Ptr_Int) is
      procedure Set (V : OUT Integer) is
      begin
         V := 7;
      end Set;
      procedure Inc (V : IN OUT Integer) is
      begin
         V := V + 1;
      end Inc;
   begin
      Set (X.all);
      Inc (X.all);
      X.all := X.all + 1;
   end P;

   type Arr is array (1 .. 3) of Integer;
   type Ptr_Arr is access Arr;
   PA : Ptr_Arr := new Arr'(1, 2, 3);

   procedure Q (X : IN Ptr_Arr) is
      procedure Set (V : OUT Integer) is
      begin
         V := 9;
      end Set;
   begin
      Set (X (2));
   end Q;
begin
   P (PI);
   Q (PA);
   Put_Line (Integer'Image (PI.all));
   Put_Line (Integer'Image (PA (1)) & Integer'Image (PA (2)) &
             Integer'Image (PA (3)));
end Access_In_Parameter_Components;
