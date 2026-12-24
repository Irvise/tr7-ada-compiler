procedure Short_Circuit_Non_Boolean is
begin
   if False and then 1 then
      null;
   end if;
end Short_Circuit_Non_Boolean;
