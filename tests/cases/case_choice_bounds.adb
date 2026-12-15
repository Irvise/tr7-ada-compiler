with Ada.Text_IO; use Ada.Text_IO;

procedure Case_Choice_Bounds is
   type T is range 1 .. 1010;
   subtype ST is T range 5 .. 7;
   V : ST := 6;
   L : Integer := 5;
   R : Integer := 7;
   subtype DST is Integer range L .. R;
   V2 : DST := 6;
   type C is new Character range 'A' .. 'D';
   X : C := 'B';
   type E is (One, Two, Three, Four);
   subtype SE is E range Two .. Three;
   W : SE := Two;
begin
   case V is
      when -1000 .. -1010 => Put_Line ("bad1");
      when T range -5 .. -6 => Put_Line ("bad2");
      when 12 .. 11 | ST range 1000 .. 99 => Put_Line ("bad3");
      when ST range 6 .. 6 => Put_Line ("six");
      when T range ST'Base'Last .. ST'Base'First => Put_Line ("bad5");
      when others => Put_Line ("other");
   end case;

   case X is
      when C range C'Base'Last .. C'Base'First
               | C range 'Z' .. ' ' => Put_Line ("bad-c");
      when C => Put_Line ("c-ok");
      when others => Put_Line ("other-c");
   end case;

   case W is
      when SE => Put_Line ("se-ok");
      when others => Put_Line ("bad-w");
   end case;

   case V2 is
      when 30000 => Put_Line ("bad-out");
      when 6 => Put_Line ("out-of-subtype-choice");
      when others => Put_Line ("other2");
   end case;
end Case_Choice_Bounds;
