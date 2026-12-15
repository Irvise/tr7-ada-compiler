with Ada.Text_IO; use Ada.Text_IO;

procedure Task_Entry_Return is
   protected P is
      entry E (X : Integer; Done : out Boolean);
   end P;

   protected body P is
      entry E (X : Integer; Done : out Boolean) when True is
      begin
         Done := X > 0;
         if Done then
            return;
         end if;
         Done := False;
      end E;
   end P;

   task T is
      entry Go (X : Integer);
   end T;

   task body T is
   begin
      accept Go (X : Integer) do
         Put_Line ("accept" & Integer'Image (X));
         if X > 0 then
            return;
         end if;
         Put_Line ("after-return");
      end Go;
   end T;

   D : Boolean;
begin
   P.E (1, D);
   Put_Line (Boolean'Image (D));
   T.Go (2);
   Put_Line ("done");
end Task_Entry_Return;
