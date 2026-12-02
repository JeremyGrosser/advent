with AOC;

procedure Day2 is
   type Waypoint is (Red, Orange, Yellow, Green, Blue, Violet);
   Invalid_Waypoint : exception;

   function To_Waypoint
      (Ch : Character)
      return Waypoint
   is (case Ch is
         when 'r' => Red,
         when 'o' => Orange,
         when 'y' => Yellow,
         when 'g' => Green,
         when 'b' => Blue,
         when 'v' => Violet,
         when others => raise Invalid_Waypoint);

   function Next_Waypoint
      (W : Waypoint)
      return Waypoint
   is
   begin
      if W = Waypoint'Last then
         return Waypoint'First;
      else
         return Waypoint'Succ (W);
      end if;
   end Next_Waypoint;

   function Distance
      (From, To : Waypoint)
      return Natural
   is
      X : Waypoint := From;
      N : Natural := 0;
   begin
      if From = To then
         N := 1;
         X := Next_Waypoint (From);
      end if;

      while X /= To loop
         X := Next_Waypoint (X);
         N := N + 1;
      end loop;
      return N;
   end Distance;

   type Waypoint_Array is array (Waypoint) of Natural;

   No_Waypoints : exception;
   function Max_Distance
      (W      : Waypoint;
       Counts : Waypoint_Array)
       return Waypoint
   is
      D : Natural;
      Max : Natural := 0;
      Max_To : Waypoint;
   begin
      for To in Counts'Range loop
         D := Distance (W, To);
         if Counts (To) > 0 and then D > Max then
            Max_To := To;
            Max := D;
         end if;
      end loop;
      if Max = 0 then
         raise No_Waypoints;
      else
         return Max_To;
      end if;
   end Max_Distance;

   Count : Waypoint_Array := (others => 0);

   Current  : Waypoint := Red;
   Next     : Waypoint;
   D        : Natural;
   Traveled : Natural := 0;
   Ch       : Character;
begin
   while not AOC.End_Of_Input loop
      Ch := AOC.Next;
      begin
         Next := To_Waypoint (Ch);
      exception
         when Invalid_Waypoint =>
            exit;
      end;
      Count (Next) := Count (Next) + 1;
      D := Distance (Current, Next);
      Traveled := Traveled + D;
      Current := Next;
   end loop;

   AOC.Log ("Part 1");
   AOC.Put_Integer (Traveled);
   Current := Red;
   Traveled := 0;

   loop
      begin
         Next := Max_Distance (Current, Count);
      exception
         when No_Waypoints =>
            exit;
      end;
      D := Distance (Current, Next);
      Traveled := Traveled + D;
      Count (Next) := Count (Next) - 1;
      Current := Next;
   end loop;

   AOC.Log ("Part 2");
   AOC.Put_Integer (Traveled);
end Day2;
