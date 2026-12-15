with Ada.Text_IO; use Ada.Text_IO;
with Ada.Task_Identification;
with Ada.Exceptions;
with System;

procedure Context_Arrays_Identity is
   use type System.Address;
   use type Ada.Exceptions.Exception_Id;
   type A is array (Boolean range <>) of Integer;
   type R (D : Boolean) is record
      C1 : Character;
      case D is
         when False =>
            C2 : A (False .. D);
         when True =>
            C4 : Boolean;
      end case;
   end record;

   procedure Fill (X : out R) is
   begin
      X.C1 := 'a';
      X.C2 := (False .. False => 7);
   end Fill;

   Y : R (False);
   F : R := (D => False, C1 => 'x', C2 => (others => 9));
   type BArr is array (Boolean range False .. True) of Integer;
   BA : BArr := (others => 3);
   X : aliased Integer := 1;
   Other : Integer := 2;
   E1, E2 : exception;
   Task1 : Boolean;
begin
   Fill (Y);
   Put_Line (Integer'Image (Y.C2 (False)));
   Put_Line (Integer'Image (F.C2 (False)));
   Put_Line (Integer'Image (BA (False)) & Integer'Image (BA (True)));
   Put_Line (Boolean'Image (X'Address = X'Address));
   Put_Line (Boolean'Image (X'Address /= Other'Address));
   Put_Line (Boolean'Image (E1'Identity = E1'Identity));
   Put_Line (Boolean'Image (E1'Identity /= E2'Identity));
   Task1 := True;
   Put_Line (Boolean'Image (Task1));
end Context_Arrays_Identity;
