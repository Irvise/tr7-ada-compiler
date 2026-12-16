with Ada.Text_IO; use Ada.Text_IO;
with Ada.Calendar;
with Ada.Calendar.Formatting;

procedure Calendar_Formatting is
   use Ada.Calendar.Formatting;
   use type Ada.Calendar.Time;
   use type Duration;
   use type Ada.Calendar.Formatting.Day_Name;

   T : Ada.Calendar.Time := Time_Of
     (Year => 2008, Month => 8, Day => 31,
      Hour => 9, Minute => 52, Second => 0, Sub_Second => 0.0);
   U : Ada.Calendar.Time := Value ("2016-03-10 01:45:30.50");
   V : Ada.Calendar.Time := Time_Of
     (Year => 2020, Month => 1, Day => 1,
      Hour => 23, Minute => 30, Second => 15, Sub_Second => 0.25,
      Time_Zone => 60);
   D : Duration := Value ("32:12:04");
   N : Duration := -Value ("01:02:03.25");
   S : Ada.Calendar.Day_Duration := Seconds_Of
     (Hour => 1, Minute => 45, Second => 30, Sub_Second => 0.5);
begin
   Put_Line (Image (T));
   Put_Line (Image (T, Include_Time_Fraction => True));
   Put_Line (Integer'Image (Year (T)) & ":" & Integer'Image (Month (T)) &
             ":" & Integer'Image (Day (T)));
   Put_Line (Integer'Image (Hour (T)) & ":" & Integer'Image (Minute (T)) &
             ":" & Integer'Image (Second (T)));
   Put_Line (Boolean'Image (Sub_Second (T) = 0.0));
   Put_Line (Day_Name'Image (Day_Of_Week (T)));
   Put_Line (Day_Name'Image (Day_Of_Week (U)));
   Put_Line (Day_Name'Image (Day_Of_Week (Time_Of (2024, 2, 29, 0, 0, 0))));
   Put_Line (Day_Name'Image (Day_Of_Week (Time_Of (2000, 1, 1, 0, 0, 0))));

   Put_Line (Image (U));
   Put_Line (Image (U, Include_Time_Fraction => True));
   Put_Line (Integer'Image (Year (U)) & ":" & Integer'Image (Month (U)) &
             ":" & Integer'Image (Day (U)));
   Put_Line (Integer'Image (Hour (U)) & ":" & Integer'Image (Minute (U)) &
             ":" & Integer'Image (Second (U)));
   Put_Line (Boolean'Image (Sub_Second (U) > 0.49 and Sub_Second (U) < 0.51));

   Put_Line (Image (V));
   Put_Line (Image (V, Time_Zone => 60));
   Put_Line (Image (V, Include_Time_Fraction => True, Time_Zone => 60));
   Put_Line (Integer'Image (Year (V, 60)) & ":" & Integer'Image (Month (V, 60)) &
             ":" & Integer'Image (Day (V, 60)));
   Put_Line (Integer'Image (Hour (V, 60)) & ":" & Integer'Image (Minute (V, 60)) &
             ":" & Integer'Image (Second (V)));
   Put_Line (Integer'Image (Year (V)) & ":" & Integer'Image (Month (V)) &
             ":" & Integer'Image (Day (V)));
   Put_Line (Integer'Image (Hour (V)) & ":" & Integer'Image (Minute (V)));

   Put_Line (Boolean'Image (D = 115924.0));
   Put_Line (Boolean'Image (N = -3723.25));
   Put_Line (Boolean'Image (S = 6330.5));
   Put_Line (Image (D));
   Put_Line (Image (D, Include_Time_Fraction => True));
   Put_Line (Image (N));
   Put_Line (Image (N, Include_Time_Fraction => True));
   Put_Line (Image (Duration (6666.125), Include_Time_Fraction => True));
   Put_Line (Image (Duration (0.0)));
   Put_Line (Image (Duration (0.0), Include_Time_Fraction => True));

   declare
      T2 : Ada.Calendar.Time := U + 86400.0;
      T3 : Ada.Calendar.Time := Time_Of
        (2024, 2, 28, Seconds => 43200.0);
   begin
      Put_Line (Image (T2));
      T3 := T3 + 86400.0;
      Put_Line (Image (T3));
      Put_Line (Boolean'Image (T2 - U = 86400.0));
   end;

   declare
      T4 : Ada.Calendar.Time := Time_Of
        (Month => 8, Day => 31, Seconds => 35640.0, Year => 2020);
   begin
      Put_Line (Image (T4));
   end;

   begin
      declare
         Bad : Ada.Calendar.Time := Value ("2003-16-10 01:59:00");
      begin
         Put_Line (Image (Bad));
      end;
   exception
      when Constraint_Error => Put_Line ("CE1");
   end;
   begin
      declare
         Bad : Duration := Value ("04:87:12");
      begin
         Put_Line (Boolean'Image (Bad = 0.0));
      end;
   exception
      when Constraint_Error => Put_Line ("CE2");
   end;
   begin
      Put_Line (Image (Duration (360000.0)));
   exception
      when Ada.Calendar.Time_Error => Put_Line ("TE1");
   end;
end Calendar_Formatting;
