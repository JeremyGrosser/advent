package AOC is
   function Peek
      return Character;

   function Next
      return Character;

   procedure Advance;

   function End_Of_Input
      return Boolean;

   function Get_Integer
      return Integer;

   procedure Put_Integer
      (I : Integer);

   procedure Log
      (Message : String);
end AOC;
