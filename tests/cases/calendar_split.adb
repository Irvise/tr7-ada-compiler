with Ada.Text_IO; use Ada.Text_IO;
with Ada.Calendar;
with Ada.Calendar.Formatting;
with Ada.Calendar.Time_Zones;

procedure Calendar_Split is
   use Ada.Calendar.Formatting;
   use type Ada.Calendar.Time;
   use type Duration;

   TZ : Ada.Calendar.Time_Zones.Time_Offset := 60;
   T : Ada.Calendar.Time := Time_Of
     (2016, 3, 10, 1, 45, 30, 0.5, Time_Zone => TZ);
   Y : Ada.Calendar.Year_Number;
   Mo : Ada.Calendar.Month_Number;
   D : Ada.Calendar.Day_Number;
   H : Hour_Number;
   Mi : Minute_Number;
   S : Second_Number;
   Sub : Second_Duration;
   Secs : Ada.Calendar.Day_Duration;
   Leap : Boolean;
   L : Boolean;
begin
   Split (T, Year => Y, Month => Mo, Day => D,
          Hour => H, Minute => Mi, Second => S, Sub_Second => Sub,
          Time_Zone => TZ);
   Put_Line (Integer'Image (Y) & ":" & Integer'Image (Mo) &
             ":" & Integer'Image (D));
   Put_Line (Integer'Image (H) & ":" & Integer'Image (Mi) &
             ":" & Integer'Image (S) & ":" &
             Boolean'Image (Sub > 0.49 and Sub < 0.51));

   Split (T, Year => Y, Month => Mo, Day => D,
          Hour => H, Minute => Mi, Second => S, Sub_Second => Sub,
          Time_Zone => 0);
   Put_Line (Integer'Image (Y) & ":" & Integer'Image (Mo) &
             ":" & Integer'Image (D));
   Put_Line (Integer'Image (H) & ":" & Integer'Image (Mi) &
             ":" & Integer'Image (S));

   Split (T, Year => Y, Month => Mo, Day => D,
          Hour => H, Minute => Mi, Second => S, Sub_Second => Sub,
          Leap_Second => L, Time_Zone => TZ);
   Put_Line (Integer'Image (Y) & ":" & Integer'Image (H) &
             ":" & Integer'Image (Mi) & ":" & Integer'Image (S) &
             ":" & Boolean'Image (L));

   Leap := True;
   Split (T, Year => Y, Month => Mo, Day => D,
          Seconds => Secs, Leap_Second => Leap, Time_Zone => TZ);
   Put_Line (Integer'Image (Y) & ":" & Integer'Image (Mo) &
             ":" & Integer'Image (D) & ":" &
             Boolean'Image (Secs > 6330.49 and Secs < 6330.51));
   Put_Line (Boolean'Image (Leap));

   Split (Ada.Calendar.Day_Duration (6666.125), H, Mi, S, Sub);
   Put_Line (Integer'Image (H) & ":" & Integer'Image (Mi) &
             ":" & Integer'Image (S) & ":" &
             Boolean'Image (Sub > 0.124 and Sub < 0.126));

   Split (Ada.Calendar.Day_Duration (86400.0), H, Mi, S, Sub);
   Put_Line ("unexpected");
exception
   when Ada.Calendar.Time_Error => Put_Line ("TE");

   declare
      CT : Ada.Calendar.Time := Ada.Calendar.Time_Of
        (Month => 8, Day => 31, Seconds => 35640.0, Year => 2020);
      CY : Ada.Calendar.Year_Number;
      CMo : Ada.Calendar.Month_Number;
      CD : Ada.Calendar.Day_Number;
      CS : Ada.Calendar.Day_Duration;
   begin
      Ada.Calendar.Split (CT, CY, CMo, CD, CS);
      Put_Line (Integer'Image (CY) & ":" & Integer'Image (CMo) &
                ":" & Integer'Image (CD));
      Put_Line (Boolean'Image (CS > 35639.49 and CS < 35640.51));
   end;
end Calendar_Split;
