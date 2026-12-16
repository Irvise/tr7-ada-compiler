pragma Locking_Policy (Ceiling_Locking);

with Ada.Text_IO; use Ada.Text_IO;
with System;
with Ada.Dynamic_Priorities;

procedure Priority_Inheritance is
   package ADP renames Ada.Dynamic_Priorities;
   P1 : constant System.Priority := System.Priority'First + 5;

   Results_Base : array (1 .. 4) of Boolean := (others => False);

   task type Child (N : Integer) is
      pragma Priority (P1);
   end Child;

   task body Child is
   begin
      Results_Base (N) := ADP.Get_Priority = P1;
   end Child;

begin
   declare
      task Normal is
         pragma Priority (System.Default_Priority + 5);
      end Normal;

      task body Normal is
         C : Child (2);
      begin
         null;
      end Normal;

      task Interrupting is
         pragma Interrupt_Priority (System.Interrupt_Priority'First);
      end Interrupting;

      task body Interrupting is
         C : Child (3);
      begin
         null;
      end Interrupting;

      task Rendezvous is
         pragma Priority (P1);
         entry Go;
      end Rendezvous;

      task body Rendezvous is
      begin
         accept Go do
            declare
               C : Child (4);
            begin
               null;
            end;
         end Go;
      end Rendezvous;

      task Caller is
         pragma Interrupt_Priority (System.Interrupt_Priority'First);
      end Caller;

      task body Caller is
      begin
         Rendezvous.Go;
      end Caller;

      C1 : Child (1);
   begin
      null;
   end;
   for I in 1 .. 4 loop
      Put_Line (Integer'Image (I) & ":" &
                Boolean'Image (Results_Base (I)));
   end loop;
end Priority_Inheritance;
