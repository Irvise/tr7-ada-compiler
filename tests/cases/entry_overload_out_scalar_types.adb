with Ada.Text_IO; use Ada.Text_IO;

procedure Entry_Overload_Out_Scalar_Types is
   type NewInt is new Integer;
   S : String (1 .. 2) := "12";
   I, J, K : Integer := 0;
   N : NewInt;

   task T is
      entry E (I1 : Integer; N1 : out NewInt; I2 : in out Integer);
      entry E (I1 : Integer; N1 : out Integer; I2 : in out Integer);
   end T;

   task body T is
   begin
      loop
         select
            accept E (I1 : Integer; N1 : out NewInt; I2 : in out Integer) do
               S (1) := 'A';
               N1 := 0;
            end E;
         or
            accept E (I1 : Integer; N1 : out Integer; I2 : in out Integer) do
               S (2) := 'B';
               N1 := 0;
            end E;
         or
            terminate;
         end select;
      end loop;
   end T;
begin
   T.E (I, N, K);
   Put_Line ("after1 " & S);
   T.E (I, J, K);
   Put_Line ("after2 " & S);
end Entry_Overload_Out_Scalar_Types;
