pragma Style_Checks ("M120");
with AOC;

procedure Day3 is
   Width : constant Natural := AOC.Line_Length;
   Height : constant Natural := Width; --  Assume square input

   subtype Column is Integer range 0 .. Width;
   subtype Row is Integer range 0 .. Width;

   type Grid_Array is array (Row, Column) of Boolean;

   type Axis is (Y, X);
   type Position is array (Axis) of Integer;
   type Rectangle is record
      Top_Left, Bottom_Right : Position;
      Corner_Offset : Natural := 0;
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

   --  Assume Rectangle is Square
   function Side_Length
      (R : Rectangle)
      return Natural
   is (R.Bottom_Right (X) - R.Top_Left (X) + 1);

   function Contains
      (This : Grid_Array;
       Item : Position)
       return Boolean
   is (Item (Y) in Row'Range and then
       Item (X) in Column'Range and then
       This (Item (Y), Item (X)));

   procedure Insert
      (This : in out Grid_Array;
       Item : Position)
   is
   begin
      This (Item (Y), Item (X)) := True;
   end Insert;

   function Contains
      (This : Grid_Array;
       R    : Rectangle)
       return Boolean
   is
      K : Natural renames R.Corner_Offset;
      Top_Left : constant Position :=
         (Y => R.Top_Left (Y),
          X => R.Top_Left (X) + K);
      Top_Right : constant Position :=
         (Y => R.Top_Left (Y) + K,
          X => R.Bottom_Right (X));
      Bottom_Left : constant Position :=
         (Y => R.Bottom_Right (Y) - K,
          X => R.Top_Left (X));
      Bottom_Right : constant Position :=
         (Y => R.Bottom_Right (Y),
          X => R.Bottom_Right (X) - K);
   begin
      return (Contains (This, Top_Left) and then
              Contains (This, Top_Right) and then
              Contains (This, Bottom_Left) and then
              Contains (This, Bottom_Right));
   end Contains;

   Grid : Grid_Array := (others => (others => False));
   Ch : Character;
   P : Position := (0, 0);
   Result : Natural := 0;
begin
   while not AOC.End_Of_Input loop
      Ch := AOC.Next;
      case Ch is
         when '#' =>
            Insert (Grid, P);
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

   for PX in 0 .. Width loop
      for PY in 0 .. Height loop
         declare
            Pos : constant Position := (Y => PY, X => PX);
            R : Rectangle := (Pos, Pos, 0);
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
   end loop;

   AOC.Log ("Part 1");
   AOC.Put_Integer (Result);

   Result := 0;

   for PX in 0 .. Width loop
      for PY in 0 .. Height loop
         declare
            Pos : constant Position := (X => PX, Y => PY);
            R : Rectangle := (Pos, Pos, 0);
         begin
            loop
               Extend (R, 1);
               exit when R.Bottom_Right > P;
               loop
                  if Contains (Grid, R) then
                     Result := Result + 1;
                  end if;
                  R.Corner_Offset := R.Corner_Offset + 1;
                  exit when R.Corner_Offset >= Side_Length (R) - 1;
               end loop;
               R.Corner_Offset := 0;
            end loop;
         end;
      end loop;
   end loop;

   AOC.Log ("Part 2");
   AOC.Put_Integer (Result);
end Day3;
