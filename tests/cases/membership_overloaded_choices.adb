with Ada.Text_IO; use Ada.Text_IO;

procedure Membership_Overloaded_Choices is
   type Month is (Jan, Feb, Mar, Apr, May, Jun, Jul, Aug, Sep, Oct, Nov, Dec);
   type Radix is (Bin, Oct, Dec, Hex);
   type Shape is (Tri, Sqr, Pnt, Hex, Oct);

   function Item return Month is begin return Aug; end Item;
   function Item return Radix is begin return Dec; end Item;
   function Item return Shape is begin return Hex; end Item;
begin
   Put_Line (Boolean'Image (Item in Jan .. Mar));
   Put_Line (Boolean'Image (Item in Tri | Sqr | Pnt));
   Put_Line (Boolean'Image (Item not in Bin | Dec));
   Put_Line (Boolean'Image (Item not in Tri | Sqr | Hex));
   Put_Line (Boolean'Image (Item in Jan | Oct .. Dec));
   Put_Line (Boolean'Image (Item in Hex | Oct | Bin));
   Put_Line (Boolean'Image (Item not in Oct | Sqr | Hex));
   Put_Line (Boolean'Image (Item not in Dec | Hex | Oct | Bin));
end Membership_Overloaded_Choices;
