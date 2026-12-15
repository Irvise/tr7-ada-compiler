with Ada.Text_IO; use Ada.Text_IO;

procedure Expanded_Construct is
   generic
      S : Integer;
   package M is
      X : Integer := M.S;
   end M;

   package Q is new M (2);

   procedure L (R : in out Character) is
      A : Character := L.R;
   begin
      if L.A = 'x' then
         L.R := 'y';
      end if;
   end L;

   C : Character := 'x';
begin
   Put_Line (Integer'Image (Q.X));
   L (C);
   Put_Line ("" & C);
end Expanded_Construct;
