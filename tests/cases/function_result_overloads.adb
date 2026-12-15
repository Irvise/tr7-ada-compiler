with Ada.Text_IO; use Ada.Text_IO;

procedure Function_Result_Overloads is
   type T1 is array (1 .. 5) of Integer;
   type T2 is array (1 .. 5, 1 .. 5) of Integer;
   type U1 is (Mon, Tue, Wed, Thu, Fri);
   type U2 is array (U1 range Mon .. Thu) of Integer;
   type V1 is array (1 .. 5) of Boolean;

   function F return T1 is
   begin
      return (others => 1);
   end F;

   function F return T2 is
   begin
      return (others => (others => 2));
   end F;

   function G return U2 is
   begin
      return (others => 3);
   end G;

   function G return T1 is
   begin
      return (others => 4);
   end G;

   function H return T1 is
   begin
      return (others => 5);
   end H;

   function H return V1 is
   begin
      return (False, True, False, True, False);
   end H;

   B : Boolean := False;

   function P return T1 is
   begin
      return (1, 1, 1, 1, 5);
   end P;

   function P return T2 is
   begin
      return (others => (others => 2));
   end P;
begin
   Put_Line (Integer'Image (F (2)));
   Put_Line (Integer'Image (G (3)));
   B := H (2);
   Put_Line (Boolean'Image (B));
   Put_Line (Integer'Image (P (2 .. 3) (2)));
   Put_Line (Integer'Image (G (1 .. 3) (2)));
   B := H (2 .. 3) (2);
   Put_Line (Boolean'Image (B));
end Function_Result_Overloads;
