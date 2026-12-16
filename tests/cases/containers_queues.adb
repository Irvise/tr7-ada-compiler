with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Synchronized_Queue_Interfaces;
with Ada.Containers.Unbounded_Synchronized_Queues;
with Ada.Containers.Bounded_Synchronized_Queues;
with Ada.Containers.Unbounded_Priority_Queues;
with Ada.Containers.Bounded_Priority_Queues;

procedure Containers_Queues is
   use type Ada.Containers.Count_Type;
   package Ifaces is new Ada.Containers.Synchronized_Queue_Interfaces (Float);
   package UQ is new Ada.Containers.Unbounded_Synchronized_Queues
     (Queue_Interfaces => Ifaces);
   package BQ is new Ada.Containers.Bounded_Synchronized_Queues
     (Queue_Interfaces => Ifaces, Default_Capacity => 3);

   function Get_Priority (E : Float) return Integer is
   begin
      return Integer (E);
   end Get_Priority;

   package UPQ is new Ada.Containers.Unbounded_Priority_Queues
     (Queue_Interfaces => Ifaces,
      Queue_Priority   => Integer,
      Get_Priority     => Get_Priority,
      Before           => "<");
   package BPQ is new Ada.Containers.Bounded_Priority_Queues
     (Queue_Interfaces => Ifaces,
      Queue_Priority   => Integer,
      Get_Priority     => Get_Priority,
      Before           => "<",
      Default_Capacity => 4);

   U : UQ.Queue;
   B : BQ.Queue;
   UP : UPQ.Queue;
   BP : BPQ.Queue;
   V : Float := 0.0;
   Success : Boolean := False;
begin
   U.Enqueue (1.5);
   U.Enqueue (2.5);
   Put_Line (Integer'Image (Integer (U.Current_Use)) & ":" &
             Integer'Image (Integer (U.Peak_Use)));
   U.Dequeue (V);
   Put_Line (Boolean'Image (V = 1.5));
   U.Dequeue (V);
   Put_Line (Boolean'Image (V = 2.5));
   Put_Line (Integer'Image (Integer (U.Current_Use)));

   B.Enqueue (3.5);
   B.Enqueue (4.5);
   Put_Line (Integer'Image (Integer (B.Current_Use)) & ":" &
             Integer'Image (Integer (B.Peak_Use)));
   B.Dequeue (V);
   Put_Line (Boolean'Image (V = 3.5));

   UP.Enqueue (-3.0);
   UP.Enqueue (4.0);
   UP.Enqueue (-1.0);
   UP.Enqueue (2.0);
   UP.Dequeue (V);
   Put_Line (Boolean'Image (V = -3.0));
   UP.Dequeue (V);
   Put_Line (Boolean'Image (V = -1.0));
   UP.Dequeue (V);
   Put_Line (Boolean'Image (V = 2.0));
   UP.Dequeue (V);
   Put_Line (Boolean'Image (V = 4.0));

   BP.Enqueue (2.0);
   BP.Enqueue (-1.0);
   BP.Enqueue (3.0);
   BP.Enqueue (-2.0);
   BP.Dequeue_Only_High_Priority (At_Least => 0, Element => V, Success => Success);
   Put_Line (Boolean'Image (Success) & ":" & Boolean'Image (V = -2.0));
   BP.Dequeue_Only_High_Priority (At_Least => 0, Element => V, Success => Success);
   Put_Line (Boolean'Image (Success) & ":" & Boolean'Image (V = -1.0));
   BP.Dequeue_Only_High_Priority (At_Least => 0, Element => V, Success => Success);
   Put_Line (Boolean'Image (Success));
   Put_Line (Integer'Image (Integer (BP.Current_Use)));
   BP.Dequeue (V);
   Put_Line (Boolean'Image (V = 2.0));
   BP.Dequeue (V);
   Put_Line (Boolean'Image (V = 3.0));
end Containers_Queues;
