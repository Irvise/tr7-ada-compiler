with Ada.Text_IO; use Ada.Text_IO;

procedure Abstract_Dispatch is

   package P is
      type Alert is abstract tagged record
         Time : Integer := 0;
      end record;

      procedure Handle (A : in out Alert) is abstract;
      procedure Set_Time (A : in out Alert);
   end P;

   package body P is
      procedure Set_Time (A : in out Alert) is
      begin
         A.Time := A.Time + 1;
      end Set_Time;
   end P;

   use P;

   type Normal is new Alert with null record;
   procedure Handle (A : in out Normal);

   procedure Handle (A : in out Normal) is
   begin
      Set_Time (A);
   end Handle;

   X : Normal;

begin
   Handle (X);
   Put_Line (Integer'Image (X.Time));
end Abstract_Dispatch;
