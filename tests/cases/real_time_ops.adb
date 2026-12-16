with Ada.Text_IO; use Ada.Text_IO;
with Ada.Real_Time; use Ada.Real_Time;

procedure Real_Time_Ops is
   T : Time := Time_Of (1, Milliseconds (1000));
   SC : Seconds_Count;
   TS : Time_Span;
   C1, C2 : Time;
begin
   Put_Line (Boolean'Image (Time_First < Time_Last));
   Put_Line (Boolean'Image (Time_Span_First < Time_Span_Last));
   Put_Line (Boolean'Image (T = Time_Of (2, Time_Span_Zero)));

   Split (T, SC, TS);
   Put_Line (Integer'Image (Integer (SC)));
   Put_Line (Boolean'Image (TS = Time_Span_Zero));

   Put_Line (Boolean'Image (To_Duration (Milliseconds (1000)) = 1.0));
   Put_Line (Boolean'Image (To_Time_Span (2.0) = Milliseconds (2000)));
   Put_Line (Boolean'Image (Nanoseconds (1000) = Microseconds (1)));
   Put_Line (Boolean'Image (Milliseconds (2) = Microseconds (2000)));

   T := Time_Of (0, Milliseconds (500));
   Put_Line (Boolean'Image (T + Milliseconds (500) =
                            Time_Of (1, Time_Span_Zero)));
   Put_Line (Boolean'Image (Time_Of (3, Time_Span_Zero) -
                            Time_Of (1, Milliseconds (250)) =
                            Milliseconds (1750)));
   Put_Line (Boolean'Image (abs (-Time_Span_Unit) = Time_Span_Unit));
   Put_Line (Boolean'Image (Time_Span_Unit / Time_Span_Unit = 1));

   C1 := Clock;
   C2 := Clock;
   Put_Line (Boolean'Image (C2 >= C1));
end Real_Time_Ops;
