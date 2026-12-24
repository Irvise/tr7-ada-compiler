with Ada.Text_IO; use Ada.Text_IO;
procedure Task_Many_Pending is
   N : constant Integer := 32;
   Done : Integer := 0;
   task T is
      entry E;
   end T;
   task body T is
   begin
      for I in 1 .. N loop
         accept E;
         Done := Done + 1;
      end loop;
   end T;
   task C1 is
   end C1;
   task body C1 is
   begin
      T.E;
   exception
      when others => null;
   end C1;
   task C2 is
   end C2;
   task body C2 is
   begin
      T.E;
   exception
      when others => null;
   end C2;
   task C3 is
   end C3;
   task body C3 is
   begin
      T.E;
   exception
      when others => null;
   end C3;
   task C4 is
   end C4;
   task body C4 is
   begin
      T.E;
   exception
      when others => null;
   end C4;
   task C5 is
   end C5;
   task body C5 is
   begin
      T.E;
   exception
      when others => null;
   end C5;
   task C6 is
   end C6;
   task body C6 is
   begin
      T.E;
   exception
      when others => null;
   end C6;
   task C7 is
   end C7;
   task body C7 is
   begin
      T.E;
   exception
      when others => null;
   end C7;
   task C8 is
   end C8;
   task body C8 is
   begin
      T.E;
   exception
      when others => null;
   end C8;
   task C9 is
   end C9;
   task body C9 is
   begin
      T.E;
   exception
      when others => null;
   end C9;
   task C10 is
   end C10;
   task body C10 is
   begin
      T.E;
   exception
      when others => null;
   end C10;
   task C11 is
   end C11;
   task body C11 is
   begin
      T.E;
   exception
      when others => null;
   end C11;
   task C12 is
   end C12;
   task body C12 is
   begin
      T.E;
   exception
      when others => null;
   end C12;
   task C13 is
   end C13;
   task body C13 is
   begin
      T.E;
   exception
      when others => null;
   end C13;
   task C14 is
   end C14;
   task body C14 is
   begin
      T.E;
   exception
      when others => null;
   end C14;
   task C15 is
   end C15;
   task body C15 is
   begin
      T.E;
   exception
      when others => null;
   end C15;
   task C16 is
   end C16;
   task body C16 is
   begin
      T.E;
   exception
      when others => null;
   end C16;
   task C17 is
   end C17;
   task body C17 is
   begin
      T.E;
   exception
      when others => null;
   end C17;
   task C18 is
   end C18;
   task body C18 is
   begin
      T.E;
   exception
      when others => null;
   end C18;
   task C19 is
   end C19;
   task body C19 is
   begin
      T.E;
   exception
      when others => null;
   end C19;
   task C20 is
   end C20;
   task body C20 is
   begin
      T.E;
   exception
      when others => null;
   end C20;
   task C21 is
   end C21;
   task body C21 is
   begin
      T.E;
   exception
      when others => null;
   end C21;
   task C22 is
   end C22;
   task body C22 is
   begin
      T.E;
   exception
      when others => null;
   end C22;
   task C23 is
   end C23;
   task body C23 is
   begin
      T.E;
   exception
      when others => null;
   end C23;
   task C24 is
   end C24;
   task body C24 is
   begin
      T.E;
   exception
      when others => null;
   end C24;
   task C25 is
   end C25;
   task body C25 is
   begin
      T.E;
   exception
      when others => null;
   end C25;
   task C26 is
   end C26;
   task body C26 is
   begin
      T.E;
   exception
      when others => null;
   end C26;
   task C27 is
   end C27;
   task body C27 is
   begin
      T.E;
   exception
      when others => null;
   end C27;
   task C28 is
   end C28;
   task body C28 is
   begin
      T.E;
   exception
      when others => null;
   end C28;
   task C29 is
   end C29;
   task body C29 is
   begin
      T.E;
   exception
      when others => null;
   end C29;
   task C30 is
   end C30;
   task body C30 is
   begin
      T.E;
   exception
      when others => null;
   end C30;
   task C31 is
   end C31;
   task body C31 is
   begin
      T.E;
   exception
      when others => null;
   end C31;
   task C32 is
   end C32;
   task body C32 is
   begin
      T.E;
   exception
      when others => null;
   end C32;
begin
   delay 0.2;
   Put_Line (Integer'Image (Done));
end Task_Many_Pending;
