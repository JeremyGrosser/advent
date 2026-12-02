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

   Current  : Waypoint := Red;
   Next     : Waypoint;
   D : Natural;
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
      D := Distance (Current, Next);
      Traveled := Traveled + D;
      AOC.Log (Current'Image & " to " & Next'Image & " distance=" & D'Image);
      Current := Next;
   end loop;

   AOC.Log ("Part 1");
   AOC.Put_Integer (Traveled);
end Day2;
