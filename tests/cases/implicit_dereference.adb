with Ada.Text_IO; use Ada.Text_IO;

procedure Implicit_Dereference is
   type Element_Type is record
      Key : Integer := 0;
      Value : aliased Character := ' ';
   end record;
   type Data_Array is array (1 .. 5) of aliased Element_Type;
   type Collection is record
      Data : Data_Array;
   end record;
   type Reference (P : access Element_Type) is null record
      with Implicit_Dereference => P;

   function Find (C : aliased in out Collection;
                  K : Integer) return Reference is
   begin
      for I in C.Data'Range loop
         if C.Data (I).Key = K then
            return Reference'(P => C.Data (I)'Access);
         end if;
      end loop;
      return (P => null);
   end Find;

   C : aliased Collection :=
     (Data => ((Key => 1, Value => 'a'),
               (Key => 2, Value => 'b'),
               (Key => 3, Value => 'c'),
               (Key => 4, Value => 'd'),
               (Key => 5, Value => 'e')));
begin
   Find (C, 2).Value := 'z';
   Put_Line (String'(1 => Find (C, 2).Value));
   Find (C, 4) := Element_Type'(Key => 4, Value => '*');
   Put_Line (String'(1 => Find (C, 4).Value));
   begin
      if Find (C, 9).Value = 'x' then
         Put_Line ("bad");
      else
         Put_Line ("bad2");
      end if;
   exception
      when Constraint_Error => Put_Line ("null-deref");
   end;
   begin
      Find (C, 9) := Element_Type'(Key => 9, Value => 'x');
      Put_Line ("bad");
   exception
      when Constraint_Error => Put_Line ("null-assign");
   end;
end Implicit_Dereference;
