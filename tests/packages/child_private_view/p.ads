package P is
   type T is private;
   procedure Use_T;
private
   type T is range 1 .. 10;
end P;
