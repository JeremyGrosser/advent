pragma Ada_2022;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with AOC;

procedure Day1 is
   type Container_Id is range 0 .. 999;

   type Container is record
      Id    : Container_Id;
      Count : Natural;
   end record;

   function "<" (Left, Right : Container) return Boolean
   is (Left.Count < Right.Count);

   package Container_Maps is new Ada.Containers.Ordered_Maps
      (Key_Type     => Container_Id,
       Element_Type => Container);
   package Container_Vectors is new Ada.Containers.Vectors
      (Index_Type   => Positive,
       Element_Type => Container);
   package Sorting is new Container_Vectors.Generic_Sorting;
   use Container_Maps;
   use Container_Vectors;

   M : Container_Maps.Map;
   N : Container_Id;
   V : Container_Vectors.Vector;
   Result : Positive;
begin
   loop
      while not AOC.End_Of_Input and then AOC.Peek not in '0' .. '9' loop
         AOC.Advance;
      end loop;

      exit when AOC.End_Of_Input;

      N := Container_Id (AOC.Get_Integer);

      if not Contains (M, N) then
         Include (M, N, (Id => N, Count => 1));
      else
         Reference (M, N).Count := @ + 1;
      end if;
   end loop;

   for Cursor in Iterate (M) loop
      Append (V, Element (Cursor));
   end loop;

   Sorting.Sort (V);

   Result := 1;
   for I in Last_Index (V) - 2 .. Last_Index (V) loop
      Result := Result * Natural (V (I).Id);
   end loop;

   AOC.Log ("Part 1");
   AOC.Put_Integer (Result);

   Result := 1;
   for I in 1 .. 3 loop
      Result := Result * Natural (V (I).Id);
   end loop;

   AOC.Log ("Part 2");
   AOC.Put_Integer (Result);
end Day1;
