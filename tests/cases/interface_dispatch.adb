with Ada.Text_IO; use Ada.Text_IO;

procedure Interface_Dispatch is

   package P is
      type I1 is interface;
      procedure First (X : I1; R : out Natural) is abstract;

      type I2 is interface;
      procedure Second (X : in out I2; R : out Natural) is abstract;

      type D is new I1 and I2 with null record;
      procedure First (X : D; R : out Natural);
      procedure Second (X : in out D; R : out Natural);
   end P;

   package body P is
      procedure First (X : D; R : out Natural) is
      begin
         R := 10;
      end First;

      procedure Second (X : in out D; R : out Natural) is
      begin
         R := 20;
      end Second;
   end P;

   use P;

   procedure Call_First (X : I1'Class; R : out Natural) is
   begin
      First (X, R);
   end Call_First;

   procedure Call_Second (X : in out I2'Class; R : out Natural) is
   begin
      Second (X, R);
   end Call_Second;

   O : D;
   A, B : Natural;

begin
   Call_First (O, A);
   Call_Second (O, B);
   Put_Line (Natural'Image (A) & Natural'Image (B));
end Interface_Dispatch;
