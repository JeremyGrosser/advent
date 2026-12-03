package AOC is
   function Peek
      return Character;

   function Next
      return Character;

   procedure Advance;

   type Seek_From is (First, Last, Current);

   procedure Seek
      (Count : Integer;
       From  : Seek_From := Current);

   function End_Of_Input
      return Boolean;

   function Line_Length
      return Natural;

   function Get_Integer
      return Integer;

   procedure Put_Integer
      (I : Integer);

   procedure Log
      (Message : String);
end AOC;
