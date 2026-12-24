with Ada.Text_IO; use Ada.Text_IO;

procedure Environment_Entry_Blocking is
   Order : Integer := 0;

   procedure Append (Digit : Integer) is
   begin
      Order := Order * 10 + Digit;
   end Append;

   task T1 is
      entry E1;
      entry E2;
   end T1;

   task body T1 is
   begin
      accept E1 do
         Append (1);
         delay 0.01;
         Append (2);
      end E1;
      accept E2 do
         Append (3);
      end E2;
   end T1;

   task T2 is
      entry BYE;
   end T2;

   task body T2 is
   begin
      T1.E2;
      Append (4);
      accept BYE;
   end T2;
begin
   T1.E1;
   T2.BYE;
   Put_Line (Integer'Image (Order));
end Environment_Entry_Blocking;
