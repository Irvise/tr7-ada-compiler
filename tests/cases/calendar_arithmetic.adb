with Ada.Text_IO; use Ada.Text_IO;
with Ada.Calendar;
with Ada.Calendar.Formatting;
with Ada.Calendar.Arithmetic;

procedure Calendar_Arithmetic is
   use Ada.Calendar.Formatting;
   use type Ada.Calendar.Time;
   use type Ada.Calendar.Arithmetic.Day_Count;
   use type Ada.Calendar.Arithmetic.Leap_Seconds_Count;

   A : Ada.Calendar.Time := Time_Of (2016, 1, 1, 0, 0, 0, 0.0);
   B : Ada.Calendar.Time := Time_Of (2020, 1, 1, 0, 0, 0, 0.0);
   C : Ada.Calendar.Time;
   D : Ada.Calendar.Arithmetic.Day_Count;
   S : Duration;
   L : Ada.Calendar.Arithmetic.Leap_Seconds_Count;
begin
   Ada.Calendar.Arithmetic.Difference
     (Left => B, Right => A, Days => D, Seconds => S, Leap_Seconds => L);
   Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D) & ":" &
             Boolean'Image (S = 0.0) & ":" &
             Ada.Calendar.Arithmetic.Leap_Seconds_Count'Image (L));

   Ada.Calendar.Arithmetic.Difference
     (Left => A, Right => B, Days => D, Seconds => S, Leap_Seconds => L);
   Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D) & ":" &
             Boolean'Image (S = 0.0) & ":" &
             Ada.Calendar.Arithmetic.Leap_Seconds_Count'Image (L));

   Ada.Calendar.Arithmetic.Difference
     (Left => B + 3660.0, Right => B,
      Days => D, Seconds => S, Leap_Seconds => L);
   Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D) & ":" &
             Boolean'Image (S > 3659.9 and S < 3660.1) & ":" &
             Ada.Calendar.Arithmetic.Leap_Seconds_Count'Image (L));

   Ada.Calendar.Arithmetic.Difference
     (Left => A, Right => B + 3660.0,
      Days => D, Seconds => S, Leap_Seconds => L);
   Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D) & ":" &
             Boolean'Image (S < -3659.9 and S > -3660.1) & ":" &
             Ada.Calendar.Arithmetic.Leap_Seconds_Count'Image (L));

   C := A + Ada.Calendar.Arithmetic.Day_Count (2);
   Put_Line (Image (C));
   C := Ada.Calendar.Arithmetic.Day_Count (1) + C;
   Put_Line (Image (C));
   C := C - Ada.Calendar.Arithmetic.Day_Count (4);
   Put_Line (Image (C));

   D := B - A;
   Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D));
   D := A - B;
   Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D));

   declare
      A2 : Ada.Calendar.Time := A + 43200.0;
      B2 : Ada.Calendar.Time := B + 3600.0;
   begin
      D := B2 - A2;
      Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D));
      D := A2 - B2;
      Put_Line (Ada.Calendar.Arithmetic.Day_Count'Image (D));
   end;
end Calendar_Arithmetic;
