procedure Exit_Unknown_Label is
begin
   Outer : loop
      exit Missing;
   end loop Outer;
end Exit_Unknown_Label;
