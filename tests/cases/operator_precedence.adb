with Ada.Text_IO; use Ada.Text_IO;

procedure Operator_Precedence is
   T : Boolean := True;
   F : Boolean := False;

   function "AND" (L, R : Boolean) return Boolean is
   begin
      return False;
   end "AND";

   function "-" (L, R : Boolean) return Boolean is
   begin
      return True;
   end "-";

   function "+" (R : Boolean) return Boolean is
   begin
      return not R;
   end "+";

   function "*" (L, R : Boolean) return Boolean is
   begin
      return False;
   end "*";

   function "**" (L, R : Boolean) return Boolean is
   begin
      return True;
   end "**";

   procedure Show (S : String; B : Boolean) is
   begin
      if B then
         Put_Line (S & "=T");
      else
         Put_Line (S & "=F");
      end if;
   end Show;
begin
   Show ("plusT=F", (+T = F));
   Show ("T/=plusF", T /= +F);
   Show ("notT-F", (not T - F));
   Show ("T-F*T", T - F * T);
   Show ("and", True and False ** True);
end Operator_Precedence;
