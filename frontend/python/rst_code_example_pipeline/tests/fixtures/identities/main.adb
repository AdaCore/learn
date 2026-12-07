with Values;

procedure Main is
begin
   if Values.Value /= 1 then
      raise Program_Error;
   end if;
end Main;
