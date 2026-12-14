with Ada.Text_IO; use Ada.Text_IO;

procedure Generic_Package is

   type E is (A, B, C);
   type I is range -5 .. 5;

   generic
      type GE is (<>);
      type GI is range <>;
   package G is
      subtype SGE is GE range GE'Succ (GE'First) .. GE'Pred (GE'Last);
      subtype SGI is GI range GI'Succ (GI'First) .. GI'Pred (GI'Last);
   end G;

   package P is new G (E, I);
   V : P.SGI := -4;

begin
   Put_Line (Integer'Image (Integer (V)));
end Generic_Package;
