with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;

procedure Controlled_Exception_Semantics is
   Oops : exception;

   type Proc is access procedure;
   procedure Nullary is
   begin
      Put_Line ("nullary access");
   end Nullary;
   Procs : array (1 .. 1) of Proc := (1 => Nullary'Access);

   Good_Initialized : Boolean := False;
   Good_Adjusted : Boolean := False;
   Good_Finalized : Boolean := False;

   type Good is new Ada.Finalization.Controlled with record
      Adjusted : Boolean := False;
   end record;
   procedure Initialize (X : in out Good);
   procedure Adjust (X : in out Good);
   procedure Finalize (X : in out Good);
   procedure Initialize (X : in out Good) is
   begin
      Good_Initialized := True;
   end Initialize;
   procedure Adjust (X : in out Good) is
   begin
      X.Adjusted := True;
      Good_Adjusted := True;
   end Adjust;
   procedure Finalize (X : in out Good) is
   begin
      Good_Finalized := True;
   end Finalize;

   type Bad_Initialize is new Ada.Finalization.Controlled with null record;
   procedure Initialize (X : in out Bad_Initialize);
   procedure Initialize (X : in out Bad_Initialize) is
   begin
      raise Oops;
   end Initialize;

   type Bad_Adjust is new Ada.Finalization.Controlled with null record;
   procedure Adjust (X : in out Bad_Adjust);
   procedure Adjust (X : in out Bad_Adjust) is
   begin
      raise Oops;
   end Adjust;

   type Bad_Finalize is new Ada.Finalization.Controlled with null record;
   procedure Finalize (X : in out Bad_Finalize);
   procedure Finalize (X : in out Bad_Finalize) is
   begin
      raise Oops;
   end Finalize;

   type Adj_Rec is new Ada.Finalization.Controlled with record
      G : Good;
      B : Bad_Adjust;
   end record;

   type Init_Rec is new Ada.Finalization.Controlled with record
      G : Good;
      B : Bad_Initialize;
   end record;

   type Fin_Rec is new Ada.Finalization.Controlled with record
      G : Good;
      B : Bad_Finalize;
   end record;

   A, B : Adj_Rec;

   procedure Check_Finalize_Assignment is
      F1, F2 : Fin_Rec;
   begin
      Good_Finalized := False;
      begin
         F1 := F2;
         Put_Line ("unexpected fin assign");
      exception
         when Program_Error =>
            Put_Line ("fin PE " & Boolean'Image (Good_Finalized));
         when others =>
            Put_Line ("fin wrong");
      end;
   end Check_Finalize_Assignment;
begin
   Procs (1).all;

   Good_Adjusted := False;
   begin
      B := A;
      Put_Line ("unexpected assign");
   exception
      when Program_Error =>
         Put_Line ("adjust PE " & Boolean'Image (B.G.Adjusted));
      when others =>
         Put_Line ("adjust wrong");
   end;

   Good_Adjusted := False;
   Good_Finalized := False;
   begin
      declare
         C : Adj_Rec := A;
      begin
         Put_Line ("unexpected init");
      exception
         when others =>
            Put_Line ("wrong handler");
      end;
   exception
      when Program_Error =>
         Put_Line ("init PE " & Boolean'Image (Good_Adjusted) & " "
                   & Boolean'Image (Good_Finalized));
      when others =>
         Put_Line ("init wrong");
   end;

   Good_Initialized := False;
   Good_Finalized := False;
   begin
      declare
         I : Init_Rec;
      begin
         Put_Line ("unexpected init rec");
      exception
         when others =>
            Put_Line ("wrong init handler");
      end;
   exception
      when Oops =>
         Put_Line ("init Oops " & Boolean'Image (Good_Initialized));
      when others =>
         Put_Line ("init Oops wrong");
   end;

   begin
      Check_Finalize_Assignment;
   exception
      when Program_Error =>
         Put_Line ("scope fin PE");
      when others =>
         Put_Line ("scope fin wrong");
   end;

   Put_Line ("end");
end Controlled_Exception_Semantics;
