with Values;
with Ada.Text_IO; use Ada.Text_IO;

procedure Main is
begin
   Put_Line ("$message");

   if Values.Value /= 1 then
      raise Program_Error;
   end if;
end Main;
