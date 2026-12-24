with Ada.Text_IO; use Ada.Text_IO;

procedure Accept_Access_In_Parameter is
   type Int_Ptr is access Integer;
   type Arr is array (1 .. 2) of Integer;
   type Arr_Ptr is access Arr;
   PI : Int_Ptr := new Integer'(1);
   PA : Arr_Ptr := new Arr'(2, 3);

   task T is
      entry E (X : in Int_Ptr; Y : in Arr_Ptr);
   end T;

   task body T is
   begin
      accept E (X : in Int_Ptr; Y : in Arr_Ptr) do
         X.all := X.all + 4;
         Y (2) := Y (1) + 5;
      end E;
   end T;
begin
   T.E (PI, PA);
   Put_Line (Integer'Image (PI.all) & Integer'Image (PA (1)) &
             Integer'Image (PA (2)));
end Accept_Access_In_Parameter;
