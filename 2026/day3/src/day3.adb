pragma Style_Checks ("M120");
with Ada.Containers.Ordered_Maps;
with AOC;

procedure Day3 is
   type Axis is (Y, X);
   type Position is array (Axis) of Integer;
   type Rectangle is record
      Top_Left, Bottom_Right : Position;
   end record;

   procedure Extend
      (R      : in out Rectangle;
       Amount : Integer)
   is
   begin
      for Ax in Axis'Range loop
         R.Bottom_Right (Ax) := R.Bottom_Right (Ax) + Amount;
      end loop;
   end Extend;

   --  function "<" (Left, Right : Position) return Boolean
   --  is (Left (X) < Right (X) or else Left (Y) < Right (Y));

   package Position_Maps is new Ada.Containers.Ordered_Maps
      (Key_Type     => Position,
       Element_Type => Character);
   use Position_Maps;

   function Contains
      (This : Position_Maps.Map;
       R    : Rectangle)
       return Boolean
   is (Position_Maps.Contains (This, R.Top_Left) and then
       Position_Maps.Contains (This, R.Bottom_Right) and then
       Position_Maps.Contains (This, Position'(R.Top_Left (Y), R.Bottom_Right (X))) and then
       Position_Maps.Contains (This, Position'(R.Bottom_Right (Y), R.Top_Left (X))));

   Grid : Position_Maps.Map := Empty_Map;
   Ch : Character;
   P : Position := (0, 0);
   Result : Natural := 0;
begin
   while not AOC.End_Of_Input loop
      Ch := AOC.Next;
      case Ch is
         when '#' =>
            Insert (Grid, P, Ch);
            P (X) := P (X) + 1;
         when '.' =>
            P (X) := P (X) + 1;
         when ASCII.LF =>
            P (X) := 0;
            P (Y) := P (Y) + 1;
         when others =>
            raise Program_Error;
      end case;
   end loop;

   for Cursor in Iterate (Grid) loop
      declare
         Pos : constant Position := Key (Cursor);
         R : Rectangle := (Pos, Pos);
      begin
         loop
            Extend (R, 1);
            exit when R.Bottom_Right > P;
            if Contains (Grid, R) then
               Result := Result + 1;
            end if;
         end loop;
      end;
   end loop;

   AOC.Log ("Part 1");
   AOC.Put_Integer (Result);
end Day3;
